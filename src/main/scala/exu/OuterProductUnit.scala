package saturn.exu

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config._
import freechips.rocketchip.rocket._
import freechips.rocketchip.util._
import freechips.rocketchip.tile._
import chisel3.util.experimental.decode._
import chisel3.experimental.noPrefix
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
trait HasOPUParams extends HasVectorParams { this: HasCoreParameters =>
  def regsPerTileReg = (vLen/dLen) * (vLen/dLen)
  def regsPerCell = regsPerTileReg * opuParams.nMrfRegs
  def cellRegIdxBits = log2Ceil(regsPerCell)
  // A cell's MRF has one bank per architectural tile; a cell register index is
  // {tile (bank), sub-tile entry within the bank}.
  def bankEntryBits = log2Ceil(regsPerTileReg)
  def mrfBank(idx: UInt): UInt = idx >> bankEntryBits
  def mrfEntry(idx: UInt): UInt = if (bankEntryBits == 0) 0.U else idx(bankEntryBits-1, 0)
  def prodWidth = opuParams.aWidth + opuParams.bWidth

  def clusterXdim = opuParams.cWidth / opuParams.bWidth
  def clusterYdim = opuParams.cWidth / opuParams.aWidth

  def yDim = (dLen / opuParams.aWidth) / clusterYdim
  def xDim = (dLen / opuParams.bWidth) / clusterXdim

  def subTileEdge = dLen / opuParams.aWidth
  def fp8MaccLatency = 2

  // Systolic pipelining (VectorParams.opuNSystolic = N): N register stages cut
  // each side of the cluster array into N+1 sections. Clusters in a section
  // take the same controls and operands in the same cycle, and a cluster in
  // section (P, Q) takes them P+Q cycles after section (0, 0), so every
  // cluster sees the same op and readout sequence, in issue order. N = 0 is
  // the broadcast array, N = yDim-1 a stage between every two clusters.
  def opuNSystolic = vParams.opuNSystolic
  def opuSystolic = opuNSystolic > 0
  // Build the array of OuterProductSections, one per systolic section (VectorParams.opuSectionHier)
  def opuSectionHier = vParams.opuSectionHier
  // Section of cluster row (column) i: N+1 contiguous sections, as even as yDim allows
  def opuSection(i: Int) = i * (opuNSystolic + 1) / yDim
  // A readout from cluster row (column) a leaves the array opuWriteDepth(a)
  // cycles after issue, and is written to the VRF a cycle later: the readout
  // reaches the row in opuSection(a) cycles, takes (yDim - a) more to get to
  // the array edge, and is de-skewed there to the last section's timing
  def opuWriteDepth(a: Int) = opuSection(a) + opuNSystolic + (yDim - a) + 1
  def opuMaxWriteDepth = (0 until yDim).map(opuWriteDepth).max
}

// MXFP8 block scaling (VectorParams.useOpuScale)
object OPUScale {
  // FP8 operands, scaled by up to 2^+-127, and FP32 accumulators all widen exactly
  // into this format: a 10-bit exponent holds every scaled operand's (recoded
  // 881..1166) and their product's, so neither ever rounds
  val W = new FType(10, 24)
  val one = 127 // e8m0 1.0

  // x * 2^(s-127) for an e8m0 scale s, on a recoded W operand. Zero, Inf and NaN
  // keep their codes (Inf scaled is Inf); s = 0xFF (e8m0 NaN) makes any operand NaN.
  def scale(x: UInt, s: UInt): UInt = {
    val sign  = x(W.exp + W.sig)
    val exp   = x(W.exp + W.sig - 1, W.sig - 1)
    val fract = x(W.sig - 2, 0)
    val zero    = exp(W.exp, W.exp - 2) === 0.U
    val special = exp(W.exp, W.exp - 1) === 3.U
    val scaled  = (exp +& s - one.U)(W.exp, 0)
    val nan     = "b111".U ## 0.U((W.exp - 2).W)
    Cat(sign, Mux(s.andR, nan, Mux(zero || special, exp, scaled)), fract)
  }
}

/** MulAddRecFNPipe (a * b + c, latency <= 2) with its operands in a wider
  * format (expWidth, sigWidth) than its result (outExpWidth, outSigWidth): the
  * exact sum is rounded once, straight into the result's format.
  *
  * mulSigBitsA (mulSigBitsB) < sigWidth: a's (b's) significand has only its
  * top that many bits nonzero (an FP8 operand widened, or an FP8-precision
  * scale), so the multiplier is built that wide. addABypass: `addA` (an input)
  * adds a instead of a * b; b must then be 1.0 (any exponent), and a's full
  * significand takes the product's place, exactly the full multiplier's a * 1.0. */
class OPUScaledFMAPipe(latency: Int, expWidth: Int, sigWidth: Int, outExpWidth: Int, outSigWidth: Int,
                       mulSigBitsA: Int = 0, mulSigBitsB: Int = 0, addABypass: Boolean = false) extends Module {
  def mulBits(n: Int) = if (n > 0 && n < sigWidth) n else sigWidth
  val bitsA = mulBits(mulSigBitsA)
  val bitsB = mulBits(mulSigBitsB)
  override def desiredName = s"OPUScaledFMAPipe_l${latency}_e${expWidth}_s${sigWidth}_oe${outExpWidth}_os${outSigWidth}" +
    (if (bitsA < sigWidth || bitsB < sigWidth) s"_m${bitsA}x${bitsB}" else "") + (if (addABypass) "_add" else "")
  require(latency <= 2)
  val io = IO(new Bundle {
    val validin = Input(Bool())
    val addA = if (addABypass) Some(Input(Bool())) else None
    val a = Input(UInt((expWidth + sigWidth + 1).W))
    val b = Input(UInt((expWidth + sigWidth + 1).W))
    val c = Input(UInt((expWidth + sigWidth + 1).W))
    val roundingMode   = Input(UInt(3.W))
    val detectTininess = Input(UInt(1.W))
    val out = Output(UInt((outExpWidth + outSigWidth + 1).W))
    val validout = Output(Bool())
  })

  val preMul  = Module(new hardfloat.MulAddRecFNToRaw_preMul(expWidth, sigWidth))
  val postMul = Module(new hardfloat.MulAddRecFNToRaw_postMul(expWidth, sigWidth))
  preMul.io.op := 0.U // a * b + c
  preMul.io.a := io.a
  preMul.io.b := io.b
  preMul.io.c := io.c
  val (loA, loB) = (sigWidth - bitsA, sigWidth - bitsB)
  val mul = (preMul.io.mulAddA(sigWidth - 1, loA) * preMul.io.mulAddB(sigWidth - 1, loB)) << (loA + loB)
  val product = io.addA.map(add => Mux(add, preMul.io.mulAddA << (sigWidth - 1), mul)).getOrElse(mul)
  val mulAddResult = product +& preMul.io.mulAddC

  val postmul_regs = if (latency > 0) 1 else 0
  postMul.io.fromPreMul   := Pipe(io.validin, preMul.io.toPostMul, postmul_regs).bits
  postMul.io.mulAddResult := Pipe(io.validin, mulAddResult, postmul_regs).bits
  postMul.io.roundingMode := Pipe(io.validin, io.roundingMode, postmul_regs).bits
  val rm_stage0    = Pipe(io.validin, io.roundingMode, postmul_regs).bits
  val tininess_stage0 = Pipe(io.validin, io.detectTininess, postmul_regs).bits
  val valid_stage0 = Pipe(io.validin, false.B, postmul_regs).valid

  val round = Module(new hardfloat.RoundAnyRawFNToRecFN(expWidth, sigWidth + 2, outExpWidth, outSigWidth, 0))
  val round_regs = if (latency == 2) 1 else 0
  round.io.invalidExc     := Pipe(valid_stage0, postMul.io.invalidExc, round_regs).bits
  round.io.in             := Pipe(valid_stage0, postMul.io.rawOut, round_regs).bits
  round.io.roundingMode   := Pipe(valid_stage0, rm_stage0, round_regs).bits
  round.io.detectTininess := Pipe(valid_stage0, tininess_stage0, round_regs).bits
  round.io.infiniteExc    := false.B
  io.validout := Pipe(valid_stage0, false.B, round_regs).valid
  io.out := round.io.out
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
    val sc_l = if (useOpuScale) Some(Input(UInt(8.W))) else None // e8m0 scale of this row's A
    val tsc_l = if (useOpuTileRowScale) Some(Input(UInt(opuTileRowScaleBits.W))) else None // row scale: vtadd's multiplier
    val sc_t = if (useOpuScale) Some(Input(UInt(8.W))) else None // e8m0 scale of this column's B
    // vtadd (with macc and fp8): accumulate tile tadd_src's entry at mrf_idx, scaled,
    // instead of the operands' product
    val tadd     = if (useOpuTileAdd) Some(Input(Bool())) else None
    val tadd_src = if (useOpuTileAdd) Some(Input(UInt(log2Ceil(opuParams.nMrfRegs).W))) else None
    val mrf_idx = Input(UInt(cellRegIdxBits.W)) // µarch register accumulated, zeroed or moved into
    val macc = Input(Bool())     // qualified by tm/tn enables
    val zero = Input(Bool())     // qualified by tm/tn enables
    val mvin = Input(Bool())     // qualified by cell position and vl
    val mvin_data = Input(UInt(opuParams.cWidth.W))
    val out_idx = Input(UInt(cellRegIdxBits.W)) // µarch register driven onto out (readout)
    val out = Output(UInt(opuParams.cWidth.W))
  })
  // Matrix Register + Logic. Each tile has its own single-read-port bank, so a
  // readout of one tile can share a cycle with an opacc into another (the
  // sequencers never put both on the same tile).
  val banks = Seq.fill(opuParams.nMrfRegs)(Reg(Vec(regsPerTileReg, UInt(opuParams.cWidth.W))))
  // An accumulation claims its bank's read port, and a vtadd its source tile's too,
  // at the same entry; every other bank serves the readout (the sequencers never
  // read out a vtadd's source tile while it runs)
  val tadd = io.tadd.getOrElse(false.B)
  val tadd_src = io.tadd_src.getOrElse(0.U)
  val bank_rdata = VecInit(banks.zipWithIndex.map { case (bank, b) =>
    val acc_port = io.macc && (mrfBank(io.mrf_idx) === b.U || (tadd && tadd_src === b.U))
    bank(Mux(acc_port, mrfEntry(io.mrf_idx), mrfEntry(io.out_idx)))
  })
  val acc = bank_rdata(mrfBank(io.mrf_idx))
  val tadd_data = bank_rdata(tadd_src)

  val is_fp8 = io.fp8.getOrElse(false.B)
  val int_macc = io.macc && !is_fp8
  // Zero gating (VectorParams.opuZeroGating): the int8 multiply-add only sees
  // its operands, and the accumulator, while it's doing an int8 MAC (its
  // result is used only then), so FP8 MACs and readouts don't toggle it.
  def intOperand(x: UInt): UInt = if (vParams.opuZeroGating) Mux(int_macc, x, 0.U) else x
  val a_ext = Cat(io.signed_l && intOperand(io.in_l)(opuParams.aWidth-1), intOperand(io.in_l)).asSInt
  val b_ext = Cat(io.signed_t && intOperand(io.in_t)(opuParams.bWidth-1), intOperand(io.in_t)).asSInt
  val prod = a_ext * b_ext
  val sum_int = (intOperand(acc).asSInt + prod).asUInt

  val mrf_idx_pipe = Wire(UInt(cellRegIdxBits.W))
  val fp8_macc_complete = Wire(Bool())
  val sum_fp8 = Wire(UInt(opuParams.cWidth.W))

  if (useMxOPU) {
    def widen(in: UInt, inT: FType, outT: FType, active: Bool): UInt = {
      val widen = Module(new hardfloat.RecFNToRecFN(inT.exp, inT.sig, outT.exp, outT.sig))
      // zero gating isolates the operands before they're decoded instead
      widen.io.in := (if (vParams.opuZeroGating) in else Mux(active, in, 0.U))
      widen.io.roundingMode := hardfloat.consts.round_near_even
      widen.io.detectTininess := hardfloat.consts.tininess_afterRounding
      widen.io.out
    }
    val f8macc = io.macc && is_fp8
    // Zero gating: the FP8 path, decode through FMA, only sees its operands and
    // the accumulator while it's doing an FP8 MAC. The FMA takes a, b and c in
    // the cycle validin (f8macc) is set and registers nothing otherwise, so
    // int8 MACs and readouts don't toggle it. Zero operands decode to +0,
    // which widens to +0.
    def f8Operand(x: UInt): UInt = if (vParams.opuZeroGating) Mux(f8macc, x, 0.U) else x
    // FP8 x FP8 products are exact in FP32, so widening before the FMA loses nothing
    val f8a = MXFType.E5M3.recode(fp8ToE5M3(f8Operand(io.in_l), io.e5m2_l.get))
    val f8b = MXFType.E5M3.recode(fp8ToE5M3(f8Operand(io.in_t), io.e5m2_t.get))
    if (useOpuScale) {
      // MXFP8: acc += (a * 2^(sa-127)) * (b * 2^(sb-127)), rounded once into
      // FP32. The operands widen into a 10-bit exponent, where an e8m0 scale is
      // only an exponent add and the scaled product (up to 2^+-284) is exact;
      // the FMA rounds straight to FP32 from there.
      // vtadd: acc += (src * 2^(sa-127)) * (f * 2^(sb-127)), f the row's FP32
      // scale (1.0 unless vtscale e32 set it), the same way: FP32 source and f
      // widen exactly and their product is exact in the FMA, so the scaled add is
      // rounded once too.
      // Without FP32 row scales (opuTileAddF32Scale off) b is never wider than
      // FP8's 4 significand bits: with FP8-precision row scales
      // (useOpuTileScaleFP8) the multiplier is 24 x 4 (vtadd's source entry
      // times f); without row scales a too (4 x 4), and vtadd adds its source
      // entry in the product's place (b = 1.0) instead.
      val pow2 = useOpuTileAdd && !useOpuTileRowScale
      val fma = Module(new OPUScaledFMAPipe(fp8MaccLatency, OPUScale.W.exp, OPUScale.W.sig, FType.S.exp, FType.S.sig,
        mulSigBitsA = if (useOpuTileRowScale) 0 else MXFType.E5M3.sig,
        mulSigBitsB = if (useOpuTileScaleF32) 0 else MXFType.E5M3.sig,
        addABypass = pow2))
      fma.io.validin := f8macc
      fma.io.roundingMode := io.rm.get
      fma.io.detectTininess := hardfloat.consts.tininess_afterRounding
      fma.io.addA.foreach(_ := tadd)
      val a_w = widen(f8a, MXFType.E5M3, OPUScale.W, f8macc)
      val b_w = widen(f8b, MXFType.E5M3, OPUScale.W, f8macc)
      // a stored row scale as FP32 (FP8 precision: its low 20 mantissa bits zero)
      def tscF32(x: UInt): UInt = if (useOpuTileScaleF32) x else Cat(x, 0.U(20.W))
      val (tadd_a, tadd_b) = if (useOpuTileRowScale) {
        (Mux(tadd, widen(FType.S.recode(f8Operand(tadd_data)), FType.S, OPUScale.W, f8macc && tadd), a_w),
         Mux(tadd, widen(FType.S.recode(f8Operand(tscF32(io.tsc_l.get))), FType.S, OPUScale.W, f8macc && tadd), b_w))
      } else if (useOpuTileAdd) {
        (Mux(tadd, widen(FType.S.recode(f8Operand(tadd_data)), FType.S, OPUScale.W, f8macc && tadd), a_w),
         Mux(tadd, widen(FType.S.recode("h3f800000".U(32.W)), FType.S, OPUScale.W, true.B), b_w))
      } else (a_w, b_w)
      fma.io.a := OPUScale.scale(tadd_a, f8Operand(io.sc_l.get))
      fma.io.b := OPUScale.scale(tadd_b, f8Operand(io.sc_t.get))
      fma.io.c := widen(FType.S.recode(f8Operand(acc)), FType.S, OPUScale.W, f8macc)
      sum_fp8 := FType.S.ieee(fma.io.out)
      fp8_macc_complete := fma.io.validout
    } else {
      val f8aw = widen(f8a, MXFType.E5M3, FType.S, f8macc)
      val f8bw = widen(f8b, MXFType.E5M3, FType.S, f8macc)
      val fma = Module(new MulAddRecFNPipe(fp8MaccLatency, FType.S.exp, FType.S.sig))
      fma.io.validin := f8macc
      fma.io.op := 0.U // FMA
      fma.io.roundingMode := io.rm.get
      fma.io.detectTininess := hardfloat.consts.tininess_afterRounding
      fma.io.a := f8aw
      fma.io.b := f8bw
      fma.io.c := FType.S.recode(f8Operand(acc))
      sum_fp8 := FType.S.ieee(fma.io.out)
      fp8_macc_complete := fma.io.validout
    }
    // Pipeline the destination index to match FMA latency
    mrf_idx_pipe := Pipe(f8macc, io.mrf_idx, fp8MaccLatency).bits
  } else {
    mrf_idx_pipe := 0.U
    fp8_macc_complete := false.B
    sum_fp8 := 0.U
  }

  // The sequencers never overlap an in-flight FP8 write with another access to
  // the same entry, a readout of its tile, or any non-FP8 write, so each bank
  // takes at most one write per cycle.
  for (b <- 0 until opuParams.nMrfRegs; e <- 0 until regsPerTileReg) {
    val hit = io.mrf_idx === (b * regsPerTileReg + e).U
    val fp8_hit = fp8_macc_complete && mrf_idx_pipe === (b * regsPerTileReg + e).U
    when (fp8_hit) {
      banks(b)(e) := sum_fp8
    } .elsewhen (hit && int_macc) {
      banks(b)(e) := sum_int
    } .elsewhen (hit && io.zero) {
      banks(b)(e) := 0.U
    } .elsewhen (hit && io.mvin) {
      banks(b)(e) := io.mvin_data
    }
  }
  io.out := bank_rdata(mrfBank(io.out_idx))
}

class OuterProductCluster(implicit p : Parameters) extends CoreModule()(p) with HasOPUParams {
  val io = IO(new Bundle{
    val in_l      = Input(Vec(clusterYdim, UInt(opuParams.aWidth.W)))
    val in_t      = Input(Vec(clusterXdim, UInt(opuParams.bWidth.W)))

    // Vertical readout pipe (row moves) and horizontal readout pipe (column
    // moves, only wired up when useOpuColReadout is set)
    val in_pipe     = Input(UInt(opuParams.cWidth.W))
    val out_pipe    = Output(UInt(opuParams.cWidth.W))
    val in_pipe_h   = if (useOpuColReadout) Some(Input(UInt(opuParams.cWidth.W))) else None
    val out_pipe_h  = if (useOpuColReadout) Some(Output(UInt(opuParams.cWidth.W))) else None

    // opacc / zero / move-in; row_idx/col_idx select the cell a move-in writes
    val mrf_idx = Input(UInt(cellRegIdxBits.W))
    val row_idx = Input(UInt(log2Ceil(clusterYdim).W))
    val col_idx = Input(UInt(log2Ceil(clusterXdim).W))
    // readout: register out_idx of cell (out_row_idx, out_col_idx) feeds the pipes
    val out_idx     = Input(UInt(cellRegIdxBits.W))
    val out_row_idx = Input(UInt(log2Ceil(clusterYdim).W))
    val out_col_idx = Input(UInt(log2Ceil(clusterXdim).W))

    val macc    = Input(Bool())
    val zero    = Input(Bool())
    val shift   = Input(Bool())
    val shift_h = Input(Bool())
    val mvin     = Input(Bool()) // row move into this cluster row
    val mvin_col = Input(Bool()) // column move into this cluster column
    val row_en = Input(Vec(clusterYdim, Bool())) // tile row < tm
    val col_en = Input(Vec(clusterXdim, Bool())) // tile col < tn
    val mv_en_row = Input(Bool()) // row move: element for this cluster column is < vl
    val mv_en_col = Input(Bool()) // column move: element for this cluster row is < vl

    val signed_l = Input(Bool())
    val signed_t = Input(Bool())
    val fp8    = if (useMxOPU) Some(Input(Bool())) else None
    val e5m2_l = if (useMxOPU) Some(Input(Bool())) else None
    val e5m2_t = if (useMxOPU) Some(Input(Bool())) else None
    val rm     = if (useMxOPU) Some(Input(UInt(3.W))) else None
    val sc_l   = if (useOpuScale) Some(Input(Vec(clusterYdim, UInt(8.W)))) else None // per cell row
    val tsc_l  = if (useOpuTileRowScale) Some(Input(Vec(clusterYdim, UInt(opuTileRowScaleBits.W)))) else None
    val sc_t   = if (useOpuScale) Some(Input(Vec(clusterXdim, UInt(8.W)))) else None // per cell column
    val tadd     = if (useOpuTileAdd) Some(Input(Bool())) else None
    val tadd_src = if (useOpuTileAdd) Some(Input(UInt(log2Ceil(opuParams.nMrfRegs).W))) else None
  })

  // cells(i)(j): i = cell row, j = cell column
  val cells = Seq.fill(clusterYdim, clusterXdim)(Module(new OuterProductCell))
  val cell_outs = Wire(Vec(clusterYdim, Vec(clusterXdim, UInt(opuParams.cWidth.W))))
  val pipe = Reg(UInt(opuParams.cWidth.W))

  for (i <- 0 until clusterYdim) {
    for (j <- 0 until clusterXdim) {
      val cell = cells(i)(j)

      cell.io.in_l  := io.in_l(i)
      cell.io.in_t  := io.in_t(j)
      cell.io.mrf_idx := io.mrf_idx
      cell.io.out_idx := io.out_idx
      cell.io.signed_l := io.signed_l
      cell.io.signed_t := io.signed_t
      if (useMxOPU) {
        cell.io.fp8.get := io.fp8.get
        cell.io.e5m2_l.get := io.e5m2_l.get
        cell.io.e5m2_t.get := io.e5m2_t.get
        cell.io.rm.get := io.rm.get
      }
      if (useOpuScale) {
        cell.io.sc_l.get := io.sc_l.get(i)
        cell.io.tsc_l.foreach(_ := io.tsc_l.get(i))
        cell.io.sc_t.get := io.sc_t.get(j)
      }
      if (useOpuTileAdd) {
        cell.io.tadd.get := io.tadd.get
        cell.io.tadd_src.get := io.tadd_src.get
      }
      val en = io.row_en(i) && io.col_en(j)
      cell.io.macc := io.macc && en
      cell.io.zero := io.zero && en
      cell_outs(i)(j) := cell.io.out

      // Row moves select cell (row_idx, col_idx); column moves select the
      // transposed cell (col_idx, row_idx).
      cell.io.mvin := (io.mvin     && i.U === io.row_idx && j.U === io.col_idx && io.mv_en_row) ||
                      (io.mvin_col && j.U === io.row_idx && i.U === io.col_idx && io.mv_en_col)
      cell.io.mvin_data := Mux(io.mvin_col, io.in_l.asUInt, io.in_t.asUInt)
    }
  }

  pipe := Mux(io.shift,
    io.in_pipe,
    cell_outs(io.out_row_idx)(io.out_col_idx)
  )
  io.out_pipe := pipe

  if (useOpuColReadout) {
    val pipe_h = Reg(UInt(opuParams.cWidth.W))
    pipe_h := Mux(io.shift_h,
      io.in_pipe_h.get,
      cell_outs(io.out_col_idx)(io.out_row_idx)
    )
    io.out_pipe_h.get := pipe_h
  }
}

// opacc (sf.mm), tile zero and move-in, issued by OuterProductSequencer
class OuterProductControl(implicit p: Parameters) extends CoreBundle()(p) with HasOPUParams {
  val clock_enable = Bool()

  val in_l      = Vec(yDim, Vec(clusterYdim, UInt(opuParams.aWidth.W)))
  val in_t      = Vec(xDim, Vec(clusterXdim, UInt(opuParams.bWidth.W)))
  // e8m0 block scales of the opacc's rows (A) and columns (B), laid out as in_l / in_t
  // (set in Backend from its scale registers)
  val sc_l      = if (useOpuScale) Some(Vec(yDim, Vec(clusterYdim, UInt(8.W)))) else None
  val tsc_l     = if (useOpuTileRowScale) Some(Vec(yDim, Vec(clusterYdim, UInt(opuTileRowScaleBits.W)))) else None // row scales (vtadd)
  val sc_t      = if (useOpuScale) Some(Vec(xDim, Vec(clusterXdim, UInt(8.W)))) else None
  // vtscale: write the scales at element group scale_eg (rvs2's S bytes, enabled by
  // scale_en) into tile scale_tile's row (scale_col = 0) or column scales; vtzero
  // (scale_reset) resets the tile's scales to 1.0. These go to Backend's scale
  // registers, not the array.
  val scale_wen   = if (useOpuScale) Some(Bool()) else None
  val scale_reset = if (useOpuScale) Some(Bool()) else None
  val scale_col   = if (useOpuScale) Some(Bool()) else None
  val scale_tile  = if (useOpuScale) Some(UInt(log2Ceil(opuParams.nMrfRegs).W)) else None
  val scale_eg    = if (useOpuScale) Some(UInt((log2Ceil(4 * vLen / dLen) max 1).W)) else None
  val scale_f32   = if (useOpuTileRowScale) Some(Bool()) else None // FP32 row scales, S/4 per element group
  val scale_en    = if (useOpuScale) Some(Vec(subTileEdge, Bool())) else None

  // same values broadcast horizontally (one per cluster row)
  val mrf_idx    = Vec(yDim, UInt(cellRegIdxBits.W))
  val row_idx    = Vec(yDim, UInt(log2Ceil(clusterYdim).W))
  val col_idx    = Vec(yDim, UInt(log2Ceil(clusterXdim).W))
  val macc       = Vec(yDim, Bool())
  val zero       = Vec(yDim, Bool())
  val mvin       = Vec(yDim, Bool())
  val row_en     = Vec(yDim, Vec(clusterYdim, Bool()))

  // same values broadcast vertically (one per cluster column)
  val mvin_col   = Vec(xDim, Bool())
  val col_en     = Vec(xDim, Vec(clusterXdim, Bool()))

  // per element position in a DLEN-bit group of 32-bit elements
  val mv_en      = Vec(xDim, Bool())

  // operand formats (whole array)
  val signed_l   = Bool()
  val signed_t   = Bool()
  val fp8        = if (useMxOPU) Some(Bool()) else None
  val e5m2_l     = if (useMxOPU) Some(Bool()) else None
  val e5m2_t     = if (useMxOPU) Some(Bool()) else None
  val rm         = if (useMxOPU) Some(UInt(3.W)) else None
  // vtadd (with macc and fp8): accumulate tile tadd_src, scaled, into mrf_idx's tile
  val tadd       = if (useOpuTileAdd) Some(Bool()) else None
  val tadd_src   = if (useOpuTileAdd) Some(UInt(log2Ceil(opuParams.nMrfRegs).W)) else None
}

// tile readout (sf.vtmv.v.t), issued by OuterProductReadoutSequencer
class OuterProductReadoutControl(implicit p: Parameters) extends CoreBundle()(p) with HasOPUParams {
  val clock_enable = Bool()

  // same values broadcast horizontally (one per cluster row)
  val mrf_idx    = Vec(yDim, UInt(cellRegIdxBits.W))
  val row_idx    = Vec(yDim, UInt(log2Ceil(clusterYdim).W))
  val col_idx    = Vec(yDim, UInt(log2Ceil(clusterXdim).W))
  val shift      = Vec(yDim, Bool())

  // same values broadcast vertically (one per cluster column)
  val shift_h    = Vec(xDim, Bool())
}

// Both control streams, as a systolic array (opuNSystolic > 0) registers them
// between its sections
class OuterProductArrayControl(implicit p: Parameters) extends CoreBundle()(p) with HasOPUParams {
  val op      = new OuterProductControl
  val readout = new OuterProductReadoutControl
}

// What one cluster row takes -- its row operands and enables, the op and the
// readout -- as an OuterProductSection passes it to the section east of it
class OuterProductRowControl(implicit p: Parameters) extends CoreBundle()(p) with HasOPUParams {
  val in_l        = Vec(clusterYdim, UInt(opuParams.aWidth.W))
  val row_en      = Vec(clusterYdim, Bool())
  val mv_en       = Bool()  // column move: this cluster row's element is < vl
  val mrf_idx     = UInt(cellRegIdxBits.W)
  val row_idx     = UInt(log2Ceil(clusterYdim).W)
  val col_idx     = UInt(log2Ceil(clusterXdim).W)
  val macc        = Bool()
  val zero        = Bool()
  val mvin        = Bool()
  val out_idx     = UInt(cellRegIdxBits.W)
  val out_row_idx = UInt(log2Ceil(clusterYdim).W)
  val out_col_idx = UInt(log2Ceil(clusterXdim).W)
  val shift       = Bool()
  val signed_l    = Bool()
  val signed_t    = Bool()
  val fp8         = if (useMxOPU) Some(Bool()) else None
  val e5m2_l      = if (useMxOPU) Some(Bool()) else None
  val e5m2_t      = if (useMxOPU) Some(Bool()) else None
  val rm          = if (useMxOPU) Some(UInt(3.W)) else None
  val sc_l        = if (useOpuScale) Some(Vec(clusterYdim, UInt(8.W))) else None
  val tsc_l       = if (useOpuTileRowScale) Some(Vec(clusterYdim, UInt(opuTileRowScaleBits.W))) else None
  val tadd        = if (useOpuTileAdd) Some(Bool()) else None
  val tadd_src    = if (useOpuTileAdd) Some(UInt(log2Ceil(opuParams.nMrfRegs).W)) else None
}

// What one cluster column takes -- its column operands and enables and column
// moves -- as an OuterProductSection passes it to the section south of it
class OuterProductColControl(implicit p: Parameters) extends CoreBundle()(p) with HasOPUParams {
  val in_t     = Vec(clusterXdim, UInt(opuParams.bWidth.W))
  val sc_t     = if (useOpuScale) Some(Vec(clusterXdim, UInt(8.W))) else None
  val col_en   = Vec(clusterXdim, Bool())
  val mv_en    = Bool()  // row move: this cluster column's element is < vl
  val mvin_col = Bool()
  val shift_h  = Bool()
}

// One systolic section of the array (opuSectionHier): its clusters, broadcast
// within it, and the stage registers into the next section east (rows) and
// south (columns). Every section is the same module; the last column's and
// row's outputs go unused.
class OuterProductSection(implicit p: Parameters) extends CoreModule()(p) with HasOPUParams {
  def sd = yDim / (opuNSystolic + 1)
  val io = IO(new Bundle {
    val rows_in  = Input(Vec(sd, new OuterProductRowControl))
    val rows_out = Output(Vec(sd, new OuterProductRowControl))
    val cols_in  = Input(Vec(sd, new OuterProductColControl))
    val cols_out = Output(Vec(sd, new OuterProductColControl))
    // readout pipes: vertical (row moves) per cluster column, horizontal
    // (column moves, with useOpuColReadout) per cluster row
    val pipe_in    = Input(Vec(sd, UInt(opuParams.cWidth.W)))
    val pipe_out   = Output(Vec(sd, UInt(opuParams.cWidth.W)))
    val pipe_h_in  = if (useOpuColReadout) Some(Input(Vec(sd, UInt(opuParams.cWidth.W)))) else None
    val pipe_h_out = if (useOpuColReadout) Some(Output(Vec(sd, UInt(opuParams.cWidth.W)))) else None
  })

  // The section's own reset, a register behind the tile-wide one: hardened,
  // a section then takes reset into one flop, and its clusters' reset tree
  // starts at its edge. Reset leaves the section a cycle late, while the
  // array is idle (the sequencers are, and the clock drain keeps the array
  // clocked through reset).
  val section_reset = RegNext(reset.asBool, true.B)
  val clusters = withReset(section_reset) { Seq.fill(sd, sd)(Module(new OuterProductCluster)) }
  for (i <- 0 until sd; j <- 0 until sd) {
    val cluster = clusters(i)(j)
    val row = io.rows_in(i)
    val col = io.cols_in(j)
    cluster.io.in_t      := col.in_t
    cluster.io.mvin_col  := col.mvin_col
    cluster.io.shift_h   := col.shift_h
    cluster.io.col_en    := col.col_en
    cluster.io.mv_en_row := col.mv_en
    cluster.io.in_l      := row.in_l
    cluster.io.mrf_idx   := row.mrf_idx
    cluster.io.row_idx   := row.row_idx
    cluster.io.col_idx   := row.col_idx
    cluster.io.out_idx     := row.out_idx
    cluster.io.out_row_idx := row.out_row_idx
    cluster.io.out_col_idx := row.out_col_idx
    cluster.io.macc      := row.macc
    cluster.io.zero      := row.zero
    cluster.io.shift     := row.shift
    cluster.io.mvin      := row.mvin
    cluster.io.row_en    := row.row_en
    cluster.io.mv_en_col := row.mv_en
    cluster.io.signed_l  := row.signed_l
    cluster.io.signed_t  := row.signed_t
    if (useMxOPU) {
      cluster.io.fp8.get    := row.fp8.get
      cluster.io.e5m2_l.get := row.e5m2_l.get
      cluster.io.e5m2_t.get := row.e5m2_t.get
      cluster.io.rm.get     := row.rm.get
    }
    if (useOpuScale) {
      cluster.io.sc_l.get := row.sc_l.get
      cluster.io.tsc_l.foreach(_ := row.tsc_l.get)
      cluster.io.sc_t.get := col.sc_t.get
    }
    if (useOpuTileAdd) {
      cluster.io.tadd.get := row.tadd.get
      cluster.io.tadd_src.get := row.tadd_src.get
    }
  }
  for (j <- 0 until sd) {
    clusters(0)(j).io.in_pipe := io.pipe_in(j)
    for (i <- 1 until sd) { clusters(i)(j).io.in_pipe := clusters(i-1)(j).io.out_pipe }
    io.pipe_out(j) := clusters(sd-1)(j).io.out_pipe
  }
  if (useOpuColReadout) {
    for (i <- 0 until sd) {
      clusters(i)(0).io.in_pipe_h.get := io.pipe_h_in.get(i)
      for (j <- 1 until sd) { clusters(i)(j).io.in_pipe_h.get := clusters(i)(j-1).io.out_pipe_h.get }
      io.pipe_h_out.get(i) := clusters(i)(sd-1).io.out_pipe_h.get
    }
  }
  // the stage registers into the next sections
  io.rows_out := RegNext(io.rows_in)
  io.cols_out := RegNext(io.cols_in)
}


class OuterProductUnit(implicit p: Parameters) extends CoreModule()(p) with HasOPUParams {
  require(xDim == yDim && clusterXdim == clusterYdim, "OPU array must be square")
  require(opuNSystolic >= 0 && opuNSystolic < yDim,
    s"opuNSystolic = $opuNSystolic, but a ${yDim}x${yDim}-cluster array takes 0 to ${yDim-1} stages")

  val io = IO(new Bundle {
    val op = Input(new OuterProductControl)
    val readout = Input(new OuterProductReadoutControl)
    val out = Output(Vec(xDim, UInt(opuParams.cWidth.W))) // row readout, one element per cluster column
    // column readout, one element per cluster row
    val out_col = if (useOpuColReadout) Some(Output(Vec(yDim, UInt(opuParams.cWidth.W)))) else None
    val YOU_SHALL_PASS = Output(Bool())
  })

  // clock gating
  val gated_clock = ClockGate(clock, arrayClockEnable(io.op.clock_enable || io.readout.clock_enable), "opu_clock_gate")

  // A systolic array stays clocked for 2N cycles after both control streams
  // go idle, until the last op has crossed it (the readout sequencer keeps it
  // clocked until a readout is written, which takes longer). The counter
  // starts full, so the array is also clocked through reset, which flushes
  // the controls held in its stage registers.
  def arrayClockEnable(en: Bool): Bool = if (!opuSystolic) en else {
    val drain_cycles = 2 * opuNSystolic
    val drain = RegInit(drain_cycles.U(log2Ceil(drain_cycles+1).W))
    when (en) {
      drain := drain_cycles.U
    } .elsewhen (drain =/= 0.U) {
      drain := drain - 1.U
    }
    en || drain =/= 0.U
  }

  // Force OuterProductUnit to have logic to be syn-mappable
  io.YOU_SHALL_PASS := io.op.macc(0) & io.op.macc(0) | io.readout.shift(0)
  dontTouch(io.YOU_SHALL_PASS)

  // A readout element leaving the array at cluster column (row) k is held back
  // to the last section's timing, so all of a readout's elements leave together
  def deskew(x: UInt, k: Int, name: String): UInt = withClock(gated_clock) {
    (0 until opuNSystolic - opuSection(k)).foldLeft(x)((y, s) => RegNext(y).suggestName(s"${name}_deskew_$s"))
  }

  if (!opuSectionHier) {
    val clusters = Seq.fill(yDim, xDim)(withClock(gated_clock) { Module(new OuterProductCluster) })

    // Systolic stage registers (opuNSystolic > 0). What a cluster row takes (row
    // operands and enables, the op and the readout) enters the row skewed by the
    // row's section and is registered again at each section boundary across it;
    // what a cluster column takes (column operands and enables, column moves),
    // likewise down the column. Rows and columns each carry both control streams
    // whole, and the bits nothing downstream reads are optimized away.
    case class Stages(
      rows: Seq[Seq[OuterProductArrayControl]],  // rows(i)(j): cluster row i, at cluster column j
      cols: Seq[Seq[OuterProductArrayControl]])  // cols(j)(i): cluster column j, at cluster row i
    val stages = Option.when(opuSystolic) { withClock(gated_clock) { noPrefix {
      val ctrl = Wire(new OuterProductArrayControl)
      ctrl.op := io.op
      ctrl.readout := io.readout
      def skew(name: String, n: Int) =
        (0 until n).foldLeft(ctrl)((x, k) => RegNext(x).suggestName(s"${name}_skew_$k"))
      def stage(x: OuterProductArrayControl, cut: Boolean, name: String) =
        if (cut) RegNext(x).suggestName(name) else x
      Stages(
        Seq.tabulate(yDim) { i =>
          (1 until xDim).scanLeft(skew(s"row_$i", opuSection(i))) { (x, j) =>
            stage(x, opuSection(j) != opuSection(j-1), s"row_${i}_$j")
          }
        },
        Seq.tabulate(xDim) { j =>
          (1 until yDim).scanLeft(skew(s"col_$j", opuSection(j))) { (x, i) =>
            stage(x, opuSection(i) != opuSection(i-1), s"col_${i}_$j")
          }
        })
    }}}
    // The controls cluster (i, j) takes from its cluster row, and from its cluster column
    def rowOp(i: Int, j: Int)      = stages.map(_.rows(i)(j).op).getOrElse(io.op)
    def rowReadout(i: Int, j: Int) = stages.map(_.rows(i)(j).readout).getOrElse(io.readout)
    def colOp(i: Int, j: Int)      = stages.map(_.cols(j)(i).op).getOrElse(io.op)
    def colReadout(i: Int, j: Int) = stages.map(_.cols(j)(i).readout).getOrElse(io.readout)

    for (i <- 0 until yDim) {
      for (j <- 0 until xDim) {
        val cluster = clusters(i)(j)
        // column broadcast signals
        cluster.io.in_t      := colOp(i, j).in_t(j)
        cluster.io.mvin_col  := colOp(i, j).mvin_col(j)
        cluster.io.shift_h   := colReadout(i, j).shift_h(j)
        cluster.io.col_en    := colOp(i, j).col_en(j)
        cluster.io.mv_en_row := colOp(i, j).mv_en(j)
        // row broadcast signals
        cluster.io.in_l      := rowOp(i, j).in_l(i)
        cluster.io.mrf_idx   := rowOp(i, j).mrf_idx(i)
        cluster.io.row_idx   := rowOp(i, j).row_idx(i)
        cluster.io.col_idx   := rowOp(i, j).col_idx(i)
        cluster.io.out_idx     := rowReadout(i, j).mrf_idx(i)
        cluster.io.out_row_idx := rowReadout(i, j).row_idx(i)
        cluster.io.out_col_idx := rowReadout(i, j).col_idx(i)
        cluster.io.macc      := rowOp(i, j).macc(i)
        cluster.io.zero      := rowOp(i, j).zero(i)
        cluster.io.shift     := rowReadout(i, j).shift(i)
        cluster.io.mvin      := rowOp(i, j).mvin(i)
        cluster.io.row_en    := rowOp(i, j).row_en(i)
        cluster.io.mv_en_col := rowOp(i, j).mv_en(i)
        // whole-array signals, which travel with the rows'
        cluster.io.signed_l := rowOp(i, j).signed_l
        cluster.io.signed_t := rowOp(i, j).signed_t
        if (useMxOPU) {
          cluster.io.fp8.get    := rowOp(i, j).fp8.get
          cluster.io.e5m2_l.get := rowOp(i, j).e5m2_l.get
          cluster.io.e5m2_t.get := rowOp(i, j).e5m2_t.get
          cluster.io.rm.get     := rowOp(i, j).rm.get
        }
        if (useOpuScale) {
          cluster.io.sc_l.get := rowOp(i, j).sc_l.get(i)
          cluster.io.tsc_l.foreach(_ := rowOp(i, j).tsc_l.get(i))
          cluster.io.sc_t.get := colOp(i, j).sc_t.get(j)
        }
        if (useOpuTileAdd) {
          cluster.io.tadd.get     := rowOp(i, j).tadd.get
          cluster.io.tadd_src.get := rowOp(i, j).tadd_src.get
        }
      }
    }

    // vertical readout chain (row moves)
    for (j <- 0 until xDim) {
      clusters(0)(j).io.in_pipe := 0.U
      for (i <- 1 until yDim) {
        clusters(i)(j).io.in_pipe := clusters(i-1)(j).io.out_pipe
      }
      io.out(j) := deskew(clusters(yDim-1)(j).io.out_pipe, j, s"out_$j")
    }
    // horizontal readout chain (column moves)
    if (useOpuColReadout) {
      for (i <- 0 until yDim) {
        clusters(i)(0).io.in_pipe_h.get := 0.U
        for (j <- 1 until xDim) {
          clusters(i)(j).io.in_pipe_h.get := clusters(i)(j-1).io.out_pipe_h.get
        }
        io.out_col.get(i) := deskew(clusters(i)(xDim-1).io.out_pipe_h.get, i, s"out_col_$i")
      }
    }
  } else {
    sectionArray()
  }

  // Section hierarchy (opuSectionHier): the same array, built of
  // OuterProductSections, one per systolic section, each holding its clusters
  // and the stage registers into the next section east and south. Row i still
  // enters skewed by its section and column j by its, at the array edge, so
  // the timing is the cluster array's.
  def sectionArray(): Unit = withClock(gated_clock) {
    require(opuSystolic && yDim % (opuNSystolic + 1) == 0,
      s"opuSectionHier needs opuNSystolic > 0 and sections of equal size (${yDim} cluster rows)")
    val ns = opuNSystolic + 1
    val sd = yDim / ns
    def skew[T <: Data](x: T, n: Int, name: String): T =
      (0 until n).foldLeft(x)((y, k) => RegNext(y).suggestName(s"${name}_skew_$k"))
    def rowCtrl(i: Int): OuterProductRowControl = {
      val c = Wire(new OuterProductRowControl)
      c.in_l := io.op.in_l(i)
      c.row_en := io.op.row_en(i)
      c.mv_en := io.op.mv_en(i)
      c.mrf_idx := io.op.mrf_idx(i)
      c.row_idx := io.op.row_idx(i)
      c.col_idx := io.op.col_idx(i)
      c.macc := io.op.macc(i)
      c.zero := io.op.zero(i)
      c.mvin := io.op.mvin(i)
      c.out_idx := io.readout.mrf_idx(i)
      c.out_row_idx := io.readout.row_idx(i)
      c.out_col_idx := io.readout.col_idx(i)
      c.shift := io.readout.shift(i)
      c.signed_l := io.op.signed_l
      c.signed_t := io.op.signed_t
      if (useMxOPU) {
        c.fp8.get := io.op.fp8.get
        c.e5m2_l.get := io.op.e5m2_l.get
        c.e5m2_t.get := io.op.e5m2_t.get
        c.rm.get := io.op.rm.get
      }
      c.sc_l.foreach(_ := io.op.sc_l.get(i))
      c.tsc_l.foreach(_ := io.op.tsc_l.get(i))
      c.tadd.foreach(_ := io.op.tadd.get)
      c.tadd_src.foreach(_ := io.op.tadd_src.get)
      c
    }
    def colCtrl(j: Int): OuterProductColControl = {
      val c = Wire(new OuterProductColControl)
      c.in_t := io.op.in_t(j)
      c.sc_t.foreach(_ := io.op.sc_t.get(j))
      c.col_en := io.op.col_en(j)
      c.mv_en := io.op.mv_en(j)
      c.mvin_col := io.op.mvin_col(j)
      c.shift_h := io.readout.shift_h(j)
      c
    }
    val sections = Seq.fill(ns, ns)(Module(new OuterProductSection))
    for (pr <- 0 until ns; pc <- 0 until ns) {
      val s = sections(pr)(pc).io
      s.rows_in := (if (pc == 0) VecInit(Seq.tabulate(sd)(r => skew(rowCtrl(pr*sd + r), pr, s"row_${pr*sd + r}")))
                    else sections(pr)(pc-1).io.rows_out)
      s.cols_in := (if (pr == 0) VecInit(Seq.tabulate(sd)(c => skew(colCtrl(pc*sd + c), pc, s"col_${pc*sd + c}")))
                    else sections(pr-1)(pc).io.cols_out)
      s.pipe_in := (if (pr == 0) VecInit(Seq.fill(sd)(0.U(opuParams.cWidth.W))) else sections(pr-1)(pc).io.pipe_out)
      if (useOpuColReadout) {
        s.pipe_h_in.get := (if (pc == 0) VecInit(Seq.fill(sd)(0.U(opuParams.cWidth.W))) else sections(pr)(pc-1).io.pipe_h_out.get)
      }
    }
    for (j <- 0 until xDim) {
      io.out(j) := deskew(sections(ns-1)(j / sd).io.pipe_out(j % sd), j, s"out_$j")
    }
    if (useOpuColReadout) {
      for (i <- 0 until yDim) {
        io.out_col.get(i) := deskew(sections(i / sd)(ns-1).io.pipe_h_out.get(i % sd), i, s"out_col_$i")
      }
    }
  }
}
