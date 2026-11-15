package saturn.exu

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config._
import freechips.rocketchip.rocket._
import freechips.rocketchip.util._
import freechips.rocketchip.tile._
import chisel3.util.experimental.decode._
import saturn.common._
import saturn.backend._
import hardfloat._
import scala.math._

// Declare supported types (dictates multipler instantiated)
object OPUTypes extends Enumeration { val INT32, INT16, INT8, E4M3, E5M2 = Value }

// Parameters for configured OPU
case class OPUParameters (
  val aWidth : Int = 8,
  val bWidth : Int = 8,
  val cWidth : Int = 32, // Accumulator size

  val nMrfRegs : Int = 4 // TEW=32 tiles (Xsfmm mt0, mt4, mt8, mt12)
)

// Geometry (VLEN = vLen, DLEN = dLen, R = VLEN/DLEN):
//  - The array has (DLEN/8) x (DLEN/8) cells, grouped into 4x4 clusters.
//  - A tile is TE x TE 32-bit accumulators with TE = VLEN/8. Each cell holds
//    R x R entries ("sub-tiles") of each of the 4 tiles.
//  - Tile row r = sub*S + i*yDim + I, where S = DLEN/8 is the sub-tile edge,
//    I the cluster row and i the cell row inside the cluster (columns alike).
//
// Dataflow: the clusters are split into 2^n x 2^n sections (n = opuNSystolic).
// Clusters in a section see the same op and operands in the same cycle, and
// adjacent sections are one register stage apart. Each op (one sf.mm
// outer-product step, a zero, or a move) enters section (0,0) and is applied
// by section (P,Q) P+Q cycles later: the op travels down the first cluster
// column and then along each cluster row, row operands travel right and
// column operands travel down, and both are skewed at the array edge to meet
// it. Inside a cluster, operands are broadcast to its 4x4 cells. n = 0 is a
// broadcast array and n = log2(yDim), one cluster per section, a fully
// systolic one. Every cluster sees the same op sequence in issue order, so
// ops on the tiles are ordered as in a broadcast array.
//
// A move-out loads the readout pipe of the addressed cluster row (column)
// when the op reaches it; the element then moves down (right) one cluster per
// cycle and is de-skewed across sections at the array edge. Its latency
// depends on the cluster row (column) it reads, except in a fully systolic
// array, where the wavefront makes up the difference.
trait HasOPUParams extends HasVectorParams { this: HasCoreParameters =>
  def regsPerTileReg = (vLen/dLen) * (vLen/dLen)
  def regsPerCell = regsPerTileReg * opuParams.nMrfRegs
  def cellRegIdxBits = log2Ceil(regsPerCell)
  def prodWidth = opuParams.aWidth + opuParams.bWidth

  def clusterXdim = opuParams.cWidth / opuParams.bWidth
  def clusterYdim = opuParams.cWidth / opuParams.aWidth

  def yDim = (dLen / opuParams.aWidth) / clusterYdim
  def xDim = (dLen / opuParams.bWidth) / clusterXdim

  def subTileEdge = dLen / opuParams.aWidth
  def fp8MaccLatency = 2

  // Systolic sections per side (opuNSystolic < 0: fully systolic)
  def opuSections = if (vParams.opuNSystolic < 0) yDim else 1 << vParams.opuNSystolic
  // Section of cluster row (column) i
  def opuSection(i: Int) = i / (yDim / opuSections)
  // Cycles for an op to get from section (0,0) to the far section
  def opuWaveDepth = 2 * (opuSections - 1)
  // VRF pipe-write depth of a move-out from cluster row (column) a, which is
  // written opuWriteDepth(a)+1 cycles after issue
  def opuWriteDepth(a: Int) = opuSection(a) + (opuSections - 1) + (yDim - a) + 1
  def opuMaxWriteDepth = (0 until yDim).map(opuWriteDepth).max
}

class OuterProductCell(implicit p: Parameters) extends CoreModule()(p) with HasOPUParams {

  val io = IO(new Bundle{
    // Data signals
    val in_l = Input(UInt(opuParams.aWidth.W)) // left input  (row operand, A = vs2)
    val in_t = Input(UInt(opuParams.bWidth.W)) // top input   (column operand, B = vs1)

    // Contol Signals
    val signed_l = Input(Bool()) // int8: A operand is signed
    val signed_t = Input(Bool()) // int8: B operand is signed
    val fp8 = if (useMxOPU) Some(Input(Bool())) else None     // FP8 outer product
    val e5m2_l = if (useMxOPU) Some(Input(Bool())) else None  // A operand is E5M2 (else E4M3)
    val e5m2_t = if (useMxOPU) Some(Input(Bool())) else None  // B operand is E5M2 (else E4M3)
    val rm = if (useMxOPU) Some(Input(UInt(3.W))) else None   // frm for the FP32 accumulate
    val mrf_idx = Input(UInt(cellRegIdxBits.W)) // Index for µarch register to access
    val macc = Input(Bool())     // qualified by tm/tn enables
    val zero = Input(Bool())     // qualified by tm/tn enables
    val mvin = Input(Bool())     // qualified by cell position and vl
    val mvin_data = Input(UInt(opuParams.cWidth.W))
    val out = Output(UInt(opuParams.cWidth.W))
  })
  // Matrix Register + Logic
  val regs = Reg(Vec(regsPerCell, UInt(opuParams.cWidth.W)))

  val is_fp8 = io.fp8.getOrElse(false.B)
  val int_macc = io.macc && !is_fp8
  // Operand isolation: the int8 multiply-add only sees its operands, and the
  // accumulator, while it's doing an int8 MAC (its result is used only then),
  // so FP8 MACs and readouts through regs(mrf_idx) don't toggle it.
  val in_l_int = Mux(int_macc, io.in_l, 0.U)
  val in_t_int = Mux(int_macc, io.in_t, 0.U)
  val a_ext = Cat(io.signed_l && in_l_int(opuParams.aWidth-1), in_l_int).asSInt
  val b_ext = Cat(io.signed_t && in_t_int(opuParams.bWidth-1), in_t_int).asSInt
  val prod = a_ext * b_ext
  val sum_int = (Mux(int_macc, regs(io.mrf_idx), 0.U).asSInt + prod).asUInt

  val mrf_idx_pipe = Wire(UInt(cellRegIdxBits.W))
  val fp8_macc_complete = Wire(Bool())
  val sum_fp8 = Wire(UInt(opuParams.cWidth.W))

  if (useMxOPU) {
    def widen(in: UInt, inT: FType, outT: FType): UInt = {
      val widen = Module(new hardfloat.RecFNToRecFN(inT.exp, inT.sig, outT.exp, outT.sig))
      widen.io.in := in
      widen.io.roundingMode := hardfloat.consts.round_near_even
      widen.io.detectTininess := hardfloat.consts.tininess_afterRounding
      widen.io.out
    }
    val f8macc = io.macc && is_fp8
    // Operand isolation: the FP8 path, decode through FMA, only sees its
    // operands and the accumulator while it's doing an FP8 MAC. The FMA takes
    // a, b and c in the cycle validin (f8macc) is set and registers nothing
    // otherwise, so int8 MACs and readouts through regs(mrf_idx) don't toggle
    // it. Zero operands decode to +0, which widens to +0.
    val in_l_f8 = Mux(f8macc, io.in_l, 0.U)
    val in_t_f8 = Mux(f8macc, io.in_t, 0.U)
    // FP8 x FP8 products are exact in FP32, so widening before the FMA loses nothing
    val f8a = MXFType.E5M3.recode(fp8ToE5M3(in_l_f8, io.e5m2_l.get))
    val f8b = MXFType.E5M3.recode(fp8ToE5M3(in_t_f8, io.e5m2_t.get))
    val f8aw = widen(f8a, MXFType.E5M3, FType.S)
    val f8bw = widen(f8b, MXFType.E5M3, FType.S)
    val fma = Module(new MulAddRecFNPipe(fp8MaccLatency, FType.S.exp, FType.S.sig))
    fma.io.validin := f8macc
    fma.io.op := 0.U // FMA
    fma.io.roundingMode := io.rm.get
    fma.io.detectTininess := hardfloat.consts.tininess_afterRounding
    fma.io.a := f8aw
    fma.io.b := f8bw
    fma.io.c := FType.S.recode(Mux(f8macc, regs(io.mrf_idx), 0.U))
    // Pipeline the destination index to match FMA latency
    mrf_idx_pipe := Pipe(f8macc, io.mrf_idx, fp8MaccLatency).bits

    sum_fp8 := FType.S.ieee(fma.io.out)
    fp8_macc_complete := fma.io.validout
  } else {
    mrf_idx_pipe := 0.U
    fp8_macc_complete := false.B
    sum_fp8 := 0.U
  }

  // The sequencer never overlaps an in-flight FP8 write with another access to
  // the same entry, nor with any non-FP8 operation.
  for (i <- 0 until regsPerCell) {
    val hit = io.mrf_idx === i.U
    val fp8_hit = fp8_macc_complete && mrf_idx_pipe === i.U
    when (fp8_hit) {
      regs(i) := sum_fp8
    } .elsewhen (hit && int_macc) {
      regs(i) := sum_int
    } .elsewhen (hit && io.zero) {
      regs(i) := 0.U
    } .elsewhen (hit && io.mvin) {
      regs(i) := io.mvin_data
    }
  }
  io.out := regs(io.mrf_idx)
}

// The op a cluster applies this cycle, passed on to the next cluster a cycle later
class OuterProductOp(implicit p: Parameters) extends CoreBundle()(p) with HasOPUParams {
  val mrf_idx = UInt(cellRegIdxBits.W)
  // moves: (cell row, cell column) for row moves, (cell column, cell row) for column moves
  val row_idx = UInt(log2Ceil(clusterYdim).W)
  val col_idx = UInt(log2Ceil(clusterXdim).W)

  val macc  = Bool()
  val zero  = Bool()
  val mvin  = Bool()
  val mvout = Bool()
  val col   = Bool() // move uses the column pattern

  // operand formats
  val signed_l = Bool()
  val signed_t = Bool()
  val fp8      = if (useMxOPU) Some(Bool()) else None
  val e5m2_l   = if (useMxOPU) Some(Bool()) else None
  val e5m2_t   = if (useMxOPU) Some(Bool()) else None
  val rm       = if (useMxOPU) Some(UInt(3.W)) else None
}

// Operands and enables entering one edge of the array: one per cluster row
// (left edge, travelling right) or per cluster column (top edge, travelling
// down). For the column edge, read "column" for "row" and vice versa.
class OuterProductEdge(n: Int, w: Int) extends Bundle {
  val data    = Vec(n, UInt(w.W)) // one operand per cell row, or a 32-bit move-in element
  val en      = Vec(n, Bool())    // sf.mm / sf.vtzero: tile row < tm
  val mv_sel  = Bool()            // row moves: the tile row is in this cluster row
  val mv_en   = Bool()            // column moves: this cluster row's element is < vl
}

class OuterProductCluster(implicit p : Parameters) extends CoreModule()(p) with HasOPUParams {
  val io = IO(new Bundle{
    // This cycle's op and operands
    val op  = Input(new OuterProductOp)
    val row = Input(new OuterProductEdge(clusterYdim, opuParams.aWidth))
    val col = Input(new OuterProductEdge(clusterXdim, opuParams.bWidth))

    // Vertical readout pipe (row moves) and horizontal readout pipe (column
    // moves, only wired up when useOpuColReadout is set)
    val in_pipe     = Input(Valid(UInt(opuParams.cWidth.W)))
    val out_pipe    = Output(Valid(UInt(opuParams.cWidth.W)))
    val in_pipe_h   = if (useOpuColReadout) Some(Input(Valid(UInt(opuParams.cWidth.W)))) else None
    val out_pipe_h  = if (useOpuColReadout) Some(Output(Valid(UInt(opuParams.cWidth.W)))) else None
  })

  val op = io.op

  // cells(i)(j): i = cell row, j = cell column
  val cells = Seq.fill(clusterYdim, clusterXdim)(Module(new OuterProductCell))
  val cell_outs = Wire(Vec(clusterYdim, Vec(clusterXdim, UInt(opuParams.cWidth.W))))

  for (i <- 0 until clusterYdim) {
    for (j <- 0 until clusterXdim) {
      val cell = cells(i)(j)

      cell.io.in_l  := io.row.data(i)
      cell.io.in_t  := io.col.data(j)
      cell.io.mrf_idx := op.mrf_idx
      cell.io.signed_l := op.signed_l
      cell.io.signed_t := op.signed_t
      if (useMxOPU) {
        cell.io.fp8.get := op.fp8.get
        cell.io.e5m2_l.get := op.e5m2_l.get
        cell.io.e5m2_t.get := op.e5m2_t.get
        cell.io.rm.get := op.rm.get
      }
      val en = io.row.en(i) && io.col.en(j)
      cell.io.macc := op.macc && en
      cell.io.zero := op.zero && en
      cell_outs(i)(j) := cell.io.out

      // Row moves select cell (row_idx, col_idx) of the addressed cluster row;
      // column moves the transposed cell (col_idx, row_idx) of the addressed
      // cluster column.
      cell.io.mvin := op.mvin && Mux(op.col,
        io.col.mv_sel && io.row.mv_en && j.U === op.row_idx && i.U === op.col_idx,
        io.row.mv_sel && io.col.mv_en && i.U === op.row_idx && j.U === op.col_idx)
      cell.io.mvin_data := Mux(op.col, io.row.data.asUInt, io.col.data.asUInt)
    }
  }

  // The addressed cluster row loads its readout pipe when the move-out reaches
  // it, and the element then moves down one cluster per cycle (column moves:
  // right). The sequencer keeps two elements from ever meeting in a pipe.
  def readoutPipe(load: Bool, data: UInt, in: Valid[UInt]): Valid[UInt] = {
    val out = Wire(Valid(UInt(opuParams.cWidth.W)))
    out.valid := RegNext(load || in.valid, false.B)
    out.bits := RegEnable(Mux(load, data, in.bits), load || in.valid)
    out
  }
  io.out_pipe := readoutPipe(op.mvout && !op.col && io.row.mv_sel,
    cell_outs(op.row_idx)(op.col_idx), io.in_pipe)
  if (useOpuColReadout) {
    io.out_pipe_h.get := readoutPipe(op.mvout && op.col && io.col.mv_sel,
      cell_outs(op.col_idx)(op.row_idx), io.in_pipe_h.get)
  }
}

class OuterProductControl(implicit p: Parameters) extends CoreBundle()(p) with HasOPUParams {
  val clock_enable = Bool()
  val op = new OuterProductOp

  // moves: cluster row (row moves) or cluster column (column moves) holding
  // the tile row/column
  val move_idx = UInt(log2Ceil(yDim).W)

  // per cluster row, entering the left edge of the array
  val in_l   = Vec(yDim, Vec(clusterYdim, UInt(opuParams.aWidth.W)))
  val row_en = Vec(yDim, Vec(clusterYdim, Bool())) // tile row < tm

  // per cluster column, entering the top edge of the array
  val in_t   = Vec(xDim, Vec(clusterXdim, UInt(opuParams.bWidth.W)))
  val col_en = Vec(xDim, Vec(clusterXdim, Bool())) // tile col < tn

  // per element position in a DLEN-bit group of 32-bit elements
  val mv_en  = Vec(xDim, Bool())
}


class OuterProductUnit(implicit p: Parameters) extends CoreModule()(p) with HasOPUParams {
  require(xDim == yDim && clusterXdim == clusterYdim, "OPU array must be square")
  require(vParams.opuNSystolic <= log2Ceil(yDim),
    s"opuNSystolic = ${vParams.opuNSystolic}, but a ${yDim}x${yDim}-cluster array has at most ${log2Ceil(yDim)}")

  val io = IO(new Bundle {
    val ctrl = Input(new OuterProductControl)
    // row readout, one element per cluster column
    val out = Output(Vec(xDim, UInt(opuParams.cWidth.W)))
    // column readout, one element per cluster row
    val out_col = if (useOpuColReadout) Some(Output(Vec(yDim, UInt(opuParams.cWidth.W)))) else None
    val YOU_SHALL_PASS = Output(Bool())
  })

  // clock gating
  val gated_clock = ClockGate(clock, io.ctrl.clock_enable, "opu_clock_gate")

  // Force OuterProductUnit to have logic to be syn-mappable
  io.YOU_SHALL_PASS := io.ctrl.op.macc & io.ctrl.op.macc | io.ctrl.op.mvout
  dontTouch(io.YOU_SHALL_PASS)

  // Operands entering the array edges. Move selects are decoded here, so
  // clusters don't need to know their position.
  val row_in = Wire(Vec(yDim, new OuterProductEdge(clusterYdim, opuParams.aWidth)))
  val col_in = Wire(Vec(xDim, new OuterProductEdge(clusterXdim, opuParams.bWidth)))
  for (i <- 0 until yDim) {
    row_in(i).data    := io.ctrl.in_l(i)
    row_in(i).en      := io.ctrl.row_en(i)
    row_in(i).mv_sel  := !io.ctrl.op.col && io.ctrl.move_idx === i.U
    row_in(i).mv_en   := io.ctrl.mv_en(i)
  }
  for (j <- 0 until xDim) {
    col_in(j).data    := io.ctrl.in_t(j)
    col_in(j).en      := io.ctrl.col_en(j)
    col_in(j).mv_sel  := io.ctrl.op.col && io.ctrl.move_idx === j.U
    col_in(j).mv_en   := io.ctrl.mv_en(j)
  }

  withClock(gated_clock) {
    val clusters = Seq.fill(yDim, xDim)(Module(new OuterProductCluster))

    // A register stage between adjacent sections, a broadcast within one
    def stage[T <: Data](x: T, i: Int, name: String): T =
      if (opuSection(i) != opuSection(i-1)) RegNext(x).suggestName(name) else x

    // The op enters section (0,0), travels down the first cluster column and
    // then right along each cluster row. Row operands enter cluster row i, and
    // column operands cluster column j, skewed by its section to meet it.
    val ops  = Array.ofDim[OuterProductOp](yDim, xDim)
    val rows = Array.ofDim[OuterProductEdge](yDim, xDim)
    val cols = Array.ofDim[OuterProductEdge](yDim, xDim)
    for (i <- 0 until yDim) {
      for (j <- 0 until xDim) {
        ops(i)(j) = if (j > 0) stage(ops(i)(j-1), j, s"op_${i}_${j}")
                    else if (i > 0) stage(ops(i-1)(0), i, s"op_${i}_${j}")
                    else io.ctrl.op
        rows(i)(j) = if (j > 0) stage(rows(i)(j-1), j, s"row_${i}_${j}")
                     else ShiftRegister(row_in(i), opuSection(i))
        cols(i)(j) = if (i > 0) stage(cols(i-1)(j), i, s"col_${i}_${j}")
                     else ShiftRegister(col_in(j), opuSection(j))
        clusters(i)(j).io.op  := ops(i)(j)
        clusters(i)(j).io.row := rows(i)(j)
        clusters(i)(j).io.col := cols(i)(j)
      }
    }

    // vertical readout chain (row moves). Element j of a readout reaches the
    // bottom of the array opuSection(j) cycles after element 0, so it is
    // de-skewed to leave the array with the last element.
    for (j <- 0 until xDim) {
      clusters(0)(j).io.in_pipe.valid := false.B
      clusters(0)(j).io.in_pipe.bits := 0.U
      for (i <- 1 until yDim) {
        clusters(i)(j).io.in_pipe := clusters(i-1)(j).io.out_pipe
      }
      io.out(j) := ShiftRegister(clusters(yDim-1)(j).io.out_pipe.bits, opuSections-1-opuSection(j))
    }
    // horizontal readout chain (column moves), likewise de-skewed
    if (useOpuColReadout) {
      for (i <- 0 until yDim) {
        clusters(i)(0).io.in_pipe_h.get.valid := false.B
        clusters(i)(0).io.in_pipe_h.get.bits := 0.U
        for (j <- 1 until xDim) {
          clusters(i)(j).io.in_pipe_h.get := clusters(i)(j-1).io.out_pipe_h.get
        }
        io.out_col.get(i) := ShiftRegister(clusters(i)(xDim-1).io.out_pipe_h.get.bits, opuSections-1-opuSection(i))
      }
    }
  }
}
