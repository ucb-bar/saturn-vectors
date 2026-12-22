package saturn.backend

import chisel3._
import chisel3.util._
import chisel3.experimental.dataview._
import org.chipsalliance.cde.config._
import freechips.rocketchip.rocket._
import freechips.rocketchip.util._
import freechips.rocketchip.tile._
import saturn.common._
import saturn.insns._
import scala.math._
import saturn.exu._

/** Tile geometry and move (sf.vtmv.*) addressing shared by the two OPU sequencers. */
trait HasOPUSequencerGeometry extends HasOPUParams { this: HasCoreParameters =>
  def idxW(n: Int) = log2Ceil(n) max 1
  // low log2(R) bits of a sub-tile index (empty when VLEN == DLEN)
  def subBits(x: UInt): UInt = if (vLen > dLen) x(log2Ceil(vLen / dLen)-1, 0) else 0.U(0.W)
  def R = vLen / dLen                    // element groups per vector register
  def S = subTileEdge                    // sub-tile edge in elements (DLEN/8)
  def TE = opuTE                         // tile edge (VLEN/8)
  def moveEgs = TE * opuParams.cWidth / dLen // element groups per 32-bit tile row/column
  def tssIdxBits = log2Ceil(TE)
  require(R >= 1 && isPow2(R))
  require(TE == S * R)

  // tile row -> cluster row (row move), tile col -> cluster column (column move)
  def moveCluster(tss_idx: UInt, col: Bool): UInt =
    Mux(col, tss_idx(log2Ceil(xDim)-1, 0), tss_idx(log2Ceil(yDim)-1, 0))

  // Row moves: tile row r = sub_r*S + i*yDim + I; iteration col_idx picks
  // cell column (col_idx % clusterXdim) and column sub-tile (col_idx / clusterXdim).
  // Column moves are the transpose. Returns (mrf_idx, cell row, cell column):
  // row move (scalar, iteration); a column move's cell row carries the scalar
  // cell column and its cell column the iteration cell row.
  def moveAddr(tile: UInt, tss_idx: UInt, col: Bool, col_idx: UInt): (UInt, UInt, UInt) = {
    val scalar_cell = (tss_idx >> log2Ceil(yDim))(log2Ceil(clusterYdim)-1, 0)
    val scalar_sub  = (tss_idx >> log2Ceil(S))
    val iter_cell   = col_idx(log2Ceil(clusterXdim)-1, 0)
    val iter_sub    = (col_idx >> log2Ceil(clusterXdim))

    val move_row_sub = Mux(col, subBits(iter_sub), subBits(scalar_sub))
    val move_col_sub = Mux(col, subBits(scalar_sub), subBits(iter_sub))
    (Cat(tile, move_row_sub, move_col_sub), scalar_cell, iter_cell)
  }

  // vl enables for moves, per 32-bit element position of the element group
  def moveEn(col_idx: UInt, tn: UInt): Vec[Bool] =
    VecInit.tabulate(xDim)(k => ((col_idx << log2Ceil(xDim)) +& k.U) < tn)
}

class OuterProductSequencerIO(implicit p: Parameters) extends SequencerIO(new OuterProductControl) with HasOPUParams {
  val rvs1 = Decoupled(new VectorReadReq)
  val rvs2 = Decoupled(new VectorReadReq)

  val tail = Output(Bool())

  // MRF (tile) hazards against OuterProductReadoutSequencer, one bit per tile
  val mrf_wintent     = Output(UInt(opuParams.nMrfRegs.W)) // tile this instruction has yet to write
  val mrf_inflight    = Output(UInt(opuParams.nMrfRegs.W)) // tiles with FP8 accumulations in flight
  val older_mrf_reads = Input(UInt(opuParams.nMrfRegs.W))  // tiles an older readout has yet to read
}

/** Sequences the Xsfmm v0.6.6 subset (RISC-V VME stand-in) onto the outer-product array.
  *
  *  sf.mm.{u,s}.{u,s} / sf.mm.{e4m3,e5m2}.{e4m3,e5m2} mtd, vs2, vs1   (vtype e8, w4)
  *     C[tm,tn] += A[tk,tm]^T * B[tk,tn]; A row k in vs2+2k, B row k in vs1+2k.
  *     Loop order: k, then row sub-tile, then column sub-tile. Sub-tiles outside
  *     tm x tn are skipped; elements outside it are write-disabled.
  *  sf.vtzero.t mtd                                                    (any matrix vtype)
  *  sf.vtmv.t.v rs1=TSS, vs2  /  sf.vtmv.v.t vd, rs1=TSS               (vtype e32, w1)
  *     TSS[30:29] = tile, TSS[24] = pattern (0 row, 1 column), TSS[23:0] = index.
  *  sf.vtdiscard                                                       (no-op)
  *  vtscale rs1=TSS, vs2                                  (vtype e8, w4; useOpuScale)
  *     e8m0 block scales for TSS[30:29]'s rows (TSS[24] = 0, tm of them, applied
  *     to A) or columns (1, tn, applied to B). They live in Backend, not the MRF:
  *     an opacc takes its scales when it issues, so vtscale doesn't wait for
  *     in-flight FP8 accumulations, and sf.vtzero resets its tile's scales to 1.0.
  *  vtscale rs1=TSS, vs2                                 (vtype e32, w1; useOpuTileRowScale)
  *     FP32 row scales (tm of them, from the vs2 group) for TSS[30:29]'s rows: vtadd's
  *     multiplier, 1.0 out of reset and after sf.vtzero. The column pattern is a no-op.
  *  vtadd mtd, mts                                   (any matrix vtype; useOpuTileAdd)
  *     mtd[tm,tn] += mts * f * 2^(rs-127) * 2^(cs-127), f = mtd's FP32 row scale and
  *     rs/cs its e8m0 row/column scales,
  *     rounded once into FP32 (frm; OPFVV). mtd in rd[4:3], mts in vs2[4:3]. Walks the tile
  *     like sf.vtzero and runs through the FP8 FMA pipeline as an opacc of mtd that
  *     also reads mts's bank at the same entry; younger readouts of mts wait for it,
  *     so that bank's read port is free.
  *
  * This sequencer issues everything that writes the MRF. Readouts (sf.vtmv.v.t)
  * issue from OuterProductReadoutSequencer, independently: the MRF is banked by
  * tile, so the two only interlock (younger waits for older) on the same tile.
  */
class OuterProductSequencer(implicit p: Parameters) extends Sequencer[OuterProductControl]()(p) with HasOPUSequencerGeometry {

  val opu_insns = vParams.opuInsns.filterNot(_ == SF_VTMV_V_T)

  def accepts(inst: VectorIssueInst) = !inst.vmu && new VectorDecoder(inst, opu_insns, Nil).matched

  val io = IO(new OuterProductSequencerIO)

  // registers for currently handled instruction
  val valid = RegInit(false.B)
  val inst = Reg(new BackendIssueInst)
  val head = Reg(Bool())

  val rvs1_mask = Reg(UInt(egsTotal.W))
  val rvs2_mask = Reg(UInt(egsTotal.W))

  val mm      = Reg(Bool())
  val mm_fp8  = Reg(Bool())
  val zero    = Reg(Bool())
  val mvin    = Reg(Bool())
  val scale   = Reg(Bool())   // vtscale
  val scale_f32 = Reg(Bool()) // ... of FP32 row scales (vtype e32)
  val tadd    = Reg(Bool())   // vtadd
  val tadd_src = Reg(UInt(log2Ceil(opuParams.nMrfRegs).W)) // vtadd's source tile
  val nop     = Reg(Bool())   // sf.vtdiscard, or zero-sized operation
  val col     = Reg(Bool())   // move uses the column pattern
  val tile    = Reg(UInt(log2Ceil(opuParams.nMrfRegs).W))
  val tss_idx = Reg(UInt(tssIdxBits.W))
  val signed_l = Reg(Bool())
  val signed_t = Reg(Bool())
  val e5m2_l   = Reg(Bool())
  val e5m2_t   = Reg(Bool())

  val k_idx    = Reg(UInt(2.W))
  val k_last   = Reg(UInt(2.W))
  val row_idx  = Reg(UInt(idxW(R).W))
  val row_last = Reg(UInt(idxW(R).W))
  val col_idx  = Reg(UInt(idxW(moveEgs).W))
  val col_last = Reg(UInt(idxW(moveEgs).W))

  val col_tail = col_idx === col_last
  val row_tail = row_idx === row_last
  val k_tail   = k_idx === k_last
  val tail = nop || Mux(mm, col_tail && row_tail && k_tail, Mux(zero || tadd, col_tail && row_tail, col_tail))

  io.dis.ready := !valid || (tail && io.iss.fire) && !io.dis_stall

  // Registers holding operand rows of an sf.mm (tk rows, 8/KMAX = 2 registers apart)
  def mmRowsMask(base: UInt, rows: UInt): UInt = {
    val arch = (0 until 4).map { k => Mux(k.U < rows, UIntToOH((base +& (2*k).U)(4,0), 32), 0.U(32.W)) }.reduce(_|_)
    FillInterleaved(egsPerVReg, arch)
  }

  // Take a new instruction
  when (io.dis.fire) {
    val dis_inst = io.dis.bits
    val dis_ctrl = new VectorDecoder(dis_inst, opu_insns, Seq(OPUKind))
    val kind = dis_ctrl.uint(OPUKind)
    val tss = dis_inst.rs1_data
    val tm = dis_inst.vconfig.vtype.tm
    val tn = dis_inst.vconfig.vl
    val tk = dis_inst.vconfig.vtype.tk

    val d_mm    = kind === OPUKinds.MM_INT.U || kind === OPUKinds.MM_FP8.U
    val d_zero  = kind === OPUKinds.ZERO.U
    val d_mvin  = kind === OPUKinds.MV_T_V.U
    val d_scale = (if (useOpuScale) kind === OPUKinds.SCALE.U else false.B)
    val d_tadd  = (if (useOpuTileAdd) kind === OPUKinds.TADD.U else false.B)
    val d_col   = tss(24)
    val d_scale_f32 = d_scale && (if (useOpuTileRowScale) dis_inst.vconfig.vtype.vsew === 2.U else false.B)
    val d_scale_len = Mux(d_col, tn, tm) // a scale per tile row, or per tile column
    val d_empty = Mux(d_mm, tm === 0.U || tn === 0.U || tk === 0.U,
                  Mux(d_zero || d_tadd, tm === 0.U || tn === 0.U,
                  Mux(d_mvin, tn === 0.U,
                  Mux(d_scale, d_scale_len === 0.U || (d_scale_f32 && d_col), true.B))))

    valid := true.B
    inst := dis_inst
    mm := d_mm
    mm_fp8 := kind === OPUKinds.MM_FP8.U
    zero := d_zero
    mvin := d_mvin
    scale := d_scale
    scale_f32 := d_scale_f32
    tadd := d_tadd
    tadd_src := dis_inst.rs2(4, 3)
    nop := d_empty
    col := (d_mvin || d_scale) && d_col
    // sf.mm / sf.vtzero / vtadd name the tile in rd[4:3]; moves and vtscale take it from TSS[30:29]
    tile := Mux(d_mvin || d_scale, tss(30, 29), dis_inst.rd(4, 3))
    tss_idx := tss(tssIdxBits-1, 0)
    // sf.mm.<a>.<b> (real Zvt): rd[0] describes vs2 (A) -- there is only one
    // funct6 now, A's sign/format is the tile-dest bit, not funct6. B (vs1)
    // isn't in the encoding at all: it's the vtype.altfmt CSR bit.
    signed_l := dis_inst.rd(0)
    signed_t := dis_inst.vconfig.vtype.altfmt
    e5m2_l := dis_inst.rd(0)
    e5m2_t := dis_inst.vconfig.vtype.altfmt

    k_idx := 0.U
    row_idx := 0.U
    col_idx := 0.U
    k_last := (tk - 1.U)(1, 0)
    row_last := ((tm - 1.U) >> log2Ceil(S))
    col_last := Mux(d_mvin, (tn - 1.U) >> log2Ceil(xDim),
                Mux(d_scale_f32, (d_scale_len - 1.U) >> log2Ceil(S / 4), // S/4 FP32 scales per element group
                Mux(d_scale, (d_scale_len - 1.U) >> log2Ceil(S), // S e8 scales per element group
                (tn - 1.U) >> log2Ceil(S))))

    val vs2_arch_mask = get_arch_mask(dis_inst.rs2, dis_inst.emul)
    rvs1_mask := Mux(d_mm && !d_empty, mmRowsMask(dis_inst.rs1, tk), 0.U)
    rvs2_mask := Mux(d_empty, 0.U, Mux(d_mm, mmRowsMask(dis_inst.rs2, tk),
                 Mux(d_mvin, FillInterleaved(egsPerVReg, vs2_arch_mask),
                 // TE FP32 scales: 4 registers
                 Mux(d_scale_f32, FillInterleaved(egsPerVReg, (0 until 4).map(i => UIntToOH((dis_inst.rs2 +& i.U)(4,0), 32)).reduce(_|_)),
                 Mux(d_scale, FillInterleaved(egsPerVReg, UIntToOH(dis_inst.rs2, 32)), 0.U)))))
    head := true.B
  } .elsewhen (io.iss.fire) {
    valid := !tail
    head := false.B
  }

  val renv1 = mm && !nop
  val renv2 = (mm || mvin || scale) && !nop

  // element groups read this cycle
  val mm_vs2 = (inst.rs2 +& (k_idx << 1))(4,0)
  val mm_vs1 = (inst.rs1 +& (k_idx << 1))(4,0)
  io.rvs1.bits.eg := ((mm_vs1 << log2Ceil(egsPerVReg)) +& col_idx)(log2Ceil(egsTotal)-1,0)
  io.rvs2.bits.eg := Mux(mm,
    ((mm_vs2 << log2Ceil(egsPerVReg)) +& row_idx),
    ((inst.rs2 << log2Ceil(egsPerVReg)) +& col_idx))(log2Ceil(egsTotal)-1,0)

  io.rvs1.valid := valid && renv1
  io.rvs2.valid := valid && renv2

  val oldest = inst.vat === io.vat_head
  io.rvs1.bits.oldest := oldest
  io.rvs2.bits.oldest := oldest

  // report hazards
  io.vat := inst.vat
  io.seq_hazard.valid := valid
  io.seq_hazard.bits.rintent := hazardMultiply(rvs1_mask | rvs2_mask)
  io.seq_hazard.bits.wintent := 0.U
  io.seq_hazard.bits.vat := inst.vat
  // (vtscale doesn't touch the MRF). A vtadd also claims its source tile, so a
  // younger readout of it waits instead of taking the bank's read port.
  val tiles_oh = UIntToOH(tile, opuParams.nMrfRegs) | Mux(tadd, UIntToOH(tadd_src, opuParams.nMrfRegs), 0.U)
  io.mrf_wintent := Mux(valid && !nop && !scale, tiles_oh, 0.U)

  val vs1_read_oh = Mux(renv1   , UIntToOH(io.rvs1.bits.eg), 0.U)
  val vs2_read_oh = Mux(renv2   , UIntToOH(io.rvs2.bits.eg), 0.U)

  val raw_hazard = ((vs1_read_oh | vs2_read_oh) & io.older_writes) =/= 0.U
  // an older readout of this tile has to finish reading it before it is overwritten
  // (a vtadd's source tile too: its bank's read port)
  val mrf_war_hazard = !nop && !scale && (io.older_mrf_reads & tiles_oh) =/= 0.U

  // ----------------------------------------------------------------------
  // Tile-state hazards from the pipelined FP8 FMA. A result issued at cycle t
  // is visible to accesses issued at t+3 or later.
  val mm_entry = Cat(tile, subBits(row_idx), subBits(col_idx))
  val fp8_hist_valid = RegInit(0.U(fp8MaccLatency.W))
  val fp8_hist_entry = Reg(Vec(fp8MaccLatency, UInt(mm_entry.getWidth.W)))
  def fp8_inflight(entry: UInt): Bool =
    (0 until fp8MaccLatency).map(i => fp8_hist_valid(i) && fp8_hist_entry(i) === entry).reduce(_||_)
  // a vtadd reads the source's entry as it issues, and accumulates into the destination's
  val tadd_entry = Cat(tadd_src, subBits(row_idx), subBits(col_idx))
  // (in-flight accumulations already hold their scales, so vtscale goes ahead)
  val fp8_conflict = Mux(mm && mm_fp8 && !nop, fp8_inflight(mm_entry),
    Mux(tadd && !nop, fp8_inflight(mm_entry) || fp8_inflight(tadd_entry),
    !scale && fp8_hist_valid =/= 0.U))
  // readouts of a tile also wait for its in-flight FP8 accumulations
  io.mrf_inflight := (0 until fp8MaccLatency).map { i =>
    Mux(fp8_hist_valid(i), UIntToOH(mrfBank(fp8_hist_entry(i)), opuParams.nMrfRegs), 0.U)
  }.reduce(_|_)

  val iss_valid = (valid &&
    !raw_hazard &&
    !mrf_war_hazard &&
    !fp8_conflict &&
    !(renv1 && !io.rvs1.ready) &&
    !(renv2 && !io.rvs2.ready)
  )

  io.iss.valid := iss_valid
  io.iss.bits.in_l := DontCare // set in Backend
  io.iss.bits.in_t := DontCare
  io.iss.bits.sc_l.foreach(_ := DontCare) // set in Backend
  io.iss.bits.sc_t.foreach(_ := DontCare)
  io.iss.bits.tsc_l.foreach(_ := DontCare)

  // ----------------------------------------------------------------------
  // Control signals
  val fire = io.iss.fire
  val do_mm = fire && mm && !nop
  val do_zero = fire && zero && !nop
  val do_mvin = fire && mvin && !nop
  val do_tadd = fire && tadd && !nop

  val move_cluster = moveCluster(tss_idx, col)
  val (move_mrf_idx, move_row_cell, move_col_cell) = moveAddr(tile, tss_idx, col, col_idx)
  val mrf_idx = Mux(mm || zero || tadd, mm_entry, move_mrf_idx)

  io.iss.bits.mrf_idx.foreach(_ := Mux(fire, mrf_idx, 0.U))
  io.iss.bits.row_idx.foreach(_ := Mux(fire, move_row_cell, 0.U))
  io.iss.bits.col_idx.foreach(_ := Mux(fire, move_col_cell, 0.U))
  io.iss.bits.macc.foreach(_ := do_mm || do_tadd)
  io.iss.bits.zero.foreach(_ := do_zero)

  // tm/tn write enables for sf.mm and sf.vtzero
  val tm = inst.vconfig.vtype.tm
  val tn = inst.vconfig.vl
  for (i <- 0 until yDim) {
    for (j <- 0 until clusterYdim) {
      io.iss.bits.row_en(i)(j) := ((row_idx << log2Ceil(S)) +& (i + j * yDim).U) < tm
    }
  }
  for (i <- 0 until xDim) {
    for (j <- 0 until clusterXdim) {
      io.iss.bits.col_en(i)(j) := ((col_idx << log2Ceil(S)) +& (i + j * xDim).U) < tn
    }
  }
  io.iss.bits.mv_en := moveEn(col_idx, tn)

  if (useOpuScale) {
    val scale_len = Mux(col, tn, tm)
    io.iss.bits.scale_wen.get := fire && scale && !nop
    // sf.vtzero resets its tile's scales, even with tm or tn 0 (as spike's does)
    io.iss.bits.scale_reset.get := fire && zero
    io.iss.bits.scale_col.get := col
    io.iss.bits.scale_tile.get := tile
    io.iss.bits.scale_eg.get := col_idx(io.iss.bits.scale_eg.get.getWidth-1, 0) // < R (4R for FP32)
    io.iss.bits.scale_en.get := VecInit.tabulate(S)(b => Mux(scale_f32,
      (b < S / 4).B && ((col_idx << log2Ceil(S / 4)) +& b.U) < scale_len,
      ((col_idx << log2Ceil(S)) +& b.U) < scale_len))
    io.iss.bits.scale_f32.foreach(_ := scale_f32)
  }

  io.iss.bits.signed_l := signed_l
  io.iss.bits.signed_t := signed_t
  io.iss.bits.tadd.foreach(_ := tadd)
  io.iss.bits.tadd_src.foreach(_ := tadd_src)
  if (vParams.useMxOPU) {
    io.iss.bits.fp8.get := mm_fp8 || tadd
    io.iss.bits.e5m2_l.get := e5m2_l
    io.iss.bits.e5m2_t.get := e5m2_t
    io.iss.bits.rm.get := inst.rm
  }

  // a row move-in only enables the addressed cluster row; a column move-in the addressed cluster column
  for (i <- 0 until yDim) {
    io.iss.bits.mvin(i) := do_mvin && !col && move_cluster === i.U
  }
  for (j <- 0 until xDim) {
    io.iss.bits.mvin_col(j) := do_mvin && col && move_cluster === j.U
  }

  // FP8 in-flight history
  fp8_hist_valid := (fp8_hist_valid << 1) | (do_mm && mm_fp8) | do_tadd
  fp8_hist_entry(0) := mm_entry
  for (i <- 1 until fp8MaccLatency) { fp8_hist_entry(i) := fp8_hist_entry(i-1) }

  // keep the array clocked while FP8 accumulations are in flight
  io.iss.bits.clock_enable := valid || fp8_hist_valid =/= 0.U

  // update counters and release operands (not on the tail, where a new
  // instruction may be dispatched in the same cycle)
  when (fire && !tail) {
    col_idx := col_idx + 1.U
    when (mm || zero || tadd) {
      when (col_tail) {
        col_idx := 0.U
        row_idx := row_idx + 1.U
        when (row_tail) {
          row_idx := 0.U
          k_idx := k_idx + 1.U
        }
      }
    }
    // release operand rows once their k-step is done
    when (mm && col_tail && row_tail) {
      val done = FillInterleaved(egsPerVReg, UIntToOH(mm_vs1, 32)) | FillInterleaved(egsPerVReg, UIntToOH(mm_vs2, 32))
      rvs1_mask := rvs1_mask & ~done
      rvs2_mask := rvs2_mask & ~done
    }
    when (mvin || scale) {
      rvs2_mask := rvs2_mask & ~UIntToOH(io.rvs2.bits.eg)
    }
  }

  io.busy := valid
  io.head := head
  io.tail := tail

  // +opu_trace=1: a line per cycle holding an instruction, with every reason it didn't issue
  val trace = PlusArg("opu_trace", docstring = "Print per-cycle OPU sequencer and dispatch stall reasons") =/= 0.U
  val trace_cycle = RegInit(0.U(64.W))
  trace_cycle := trace_cycle + 1.U
  when (trace && valid) {
    printf("OPS: c=%d vat=%d mm=%d zero=%d mvin=%d scale=%d tadd=%d tile=%d k=%d r=%d col=%d fire=%d raw=%d mrf_war=%d fp8=%d rvs1_nr=%d rvs2_nr=%d\n",
      trace_cycle, inst.vat, mm, zero, mvin, scale, tadd, tile, k_idx, row_idx, col_idx, fire, raw_hazard, mrf_war_hazard, fp8_conflict,
      renv1 && !io.rvs1.ready, renv2 && !io.rvs2.ready)
  }
}

class OuterProductReadoutSequencerIO(implicit p: Parameters) extends SequencerIO(new OuterProductReadoutControl) with HasOPUParams {
  val pipe_write_req = new VectorPipeWriteReqIO(opuMaxWriteDepth+1)

  val tail = Output(Bool())
  val write = Output(Valid(UInt(log2Ceil(egsTotal).W)))
  val write_mask = Output(UInt(dLen.W))
  val write_reg_enable = Output(Bool())
  val write_col = Output(Bool()) // the readout captured at write_reg_enable came from the column pipe
  val wsboard = Output(UInt(egsTotal.W))

  // MRF (tile) hazards against OuterProductSequencer, one bit per tile
  val mrf_rintent      = Output(UInt(opuParams.nMrfRegs.W)) // tile this readout has yet to read
  val older_mrf_writes = Input(UInt(opuParams.nMrfRegs.W))  // tiles older OPU instructions have yet to write
}

/** Sequences tile readouts (sf.vtmv.v.t vd, rs1=TSS) through the array's
  * readout pipes. Issues independently of OuterProductSequencer, so a readout
  * of one tile can share a cycle with an opacc into another.
  */
class OuterProductReadoutSequencer(implicit p: Parameters) extends Sequencer[OuterProductReadoutControl]()(p) with HasOPUSequencerGeometry {

  val opu_insns = Seq(SF_VTMV_V_T)

  def accepts(inst: VectorIssueInst) = !inst.vmu && new VectorDecoder(inst, opu_insns, Nil).matched

  // wsboard (write scoreboard) keeps track of inflight mvouts
  val wsboard = RegInit(0.U(egsTotal.W))
  val wsboard_write = WireInit(0.U(egsTotal.W))
  val wsboard_clear = WireInit(0.U(egsTotal.W))
  wsboard := (wsboard | wsboard_write) & ~wsboard_clear

  val io = IO(new OuterProductReadoutSequencerIO)

  // registers for currently handled instruction
  val valid = RegInit(false.B)
  val inst = Reg(new BackendIssueInst)
  val head = Reg(Bool())

  val wvd_mask = Reg(UInt(egsTotal.W))

  val nop     = Reg(Bool())   // zero-sized readout
  val col     = Reg(Bool())   // move uses the column pattern
  val tile    = Reg(UInt(log2Ceil(opuParams.nMrfRegs).W))
  val tss_idx = Reg(UInt(tssIdxBits.W))

  val col_idx  = Reg(UInt(idxW(moveEgs).W))
  val col_last = Reg(UInt(idxW(moveEgs).W))

  val tail = nop || col_idx === col_last

  io.dis.ready := (!valid || (tail && io.iss.fire)) && !io.dis_stall

  // Take a new instruction
  when (io.dis.fire) {
    val dis_inst = io.dis.bits
    val tss = dis_inst.rs1_data
    val tn = dis_inst.vconfig.vl
    val d_empty = tn === 0.U

    valid := true.B
    inst := dis_inst
    nop := d_empty
    col := tss(24)
    tile := tss(30, 29)
    tss_idx := tss(tssIdxBits-1, 0)
    col_idx := 0.U
    col_last := (tn - 1.U) >> log2Ceil(xDim)

    val vd_arch_mask = get_arch_mask(dis_inst.rd, dis_inst.emul)
    wvd_mask := Mux(d_empty, 0.U, FillInterleaved(egsPerVReg, vd_arch_mask))
    head := true.B
  } .elsewhen (io.iss.fire) {
    valid := !tail
    head := false.B
  }

  val do_mvout = !nop
  val tn = inst.vconfig.vl

  // element group written by this cycle's readout
  val wvd_eg = ((inst.rd << log2Ceil(egsPerVReg)) +& col_idx)(log2Ceil(egsTotal)-1,0)

  val oldest = inst.vat === io.vat_head

  // report hazards
  io.vat := inst.vat
  io.seq_hazard.valid := valid
  io.seq_hazard.bits.rintent := 0.U
  io.seq_hazard.bits.wintent := hazardMultiply(wvd_mask)
  io.seq_hazard.bits.vat := inst.vat
  io.wsboard := wsboard
  io.mrf_rintent := Mux(valid && do_mvout, UIntToOH(tile, opuParams.nMrfRegs), 0.U)

  val vd_write_oh = Mux(do_mvout, UIntToOH(wvd_eg), 0.U)

  val waw_hazard = (vd_write_oh & io.older_writes) =/= 0.U
  val war_hazard = (vd_write_oh & io.older_reads) =/= 0.U
  // older writes to this tile, including in-flight FP8 accumulations, land first
  val mrf_raw_hazard = do_mvout && (io.older_mrf_writes & UIntToOH(tile, opuParams.nMrfRegs)) =/= 0.U

  // ----------------------------------------------------------------------
  // Move readout. Items travel down the vertical pipe (rows) or across the
  // horizontal pipe (columns); both take (yDim + 1 - position) cycles. In a
  // systolic array (opuNSystolic > 0) a readout also takes its section's skew
  // to reach the row (column) and the de-skew at the array edge, together
  // opuWriteDepth(position) cycles.
  val move_cluster = moveCluster(tss_idx, col)
  val move_latency = if (opuSystolic) {
    VecInit((0 until yDim).map(a => opuWriteDepth(a).U(log2Ceil(opuMaxWriteDepth+1).W)))(move_cluster)
  } else ((yDim+1).U - move_cluster)

  // this avoids write-structural-conflicts from the OPU
  val exu_scheduler = Module(new PipeScheduler(1, opuMaxWriteDepth+1))
  exu_scheduler.io.reqs(0).request := valid && do_mvout
  exu_scheduler.io.reqs(0).fire := io.iss.fire
  exu_scheduler.io.reqs(0).depth := move_latency

  // this avoids write-structural-hazards on bank ports with other FUs (maybe)
  io.pipe_write_req.request := valid && do_mvout && exu_scheduler.io.reqs(0).available
  io.pipe_write_req.bank_sel := (if (vrfBankBits == 0) 1.U else UIntToOH(wvd_eg(vrfBankBits-1,0)))
  io.pipe_write_req.pipe_depth := move_latency
  io.pipe_write_req.oldest := oldest
  io.pipe_write_req.fire := io.iss.fire

  val iss_valid = (valid &&
    !waw_hazard &&
    !war_hazard &&
    !mrf_raw_hazard &&
    !(do_mvout && !io.pipe_write_req.available) &&
    !(do_mvout && !exu_scheduler.io.reqs(0).available)
  )

  io.iss.valid := iss_valid

  // ----------------------------------------------------------------------
  // Control signals
  val fire = io.iss.fire

  val (move_mrf_idx, move_row_cell, move_col_cell) = moveAddr(tile, tss_idx, col, col_idx)
  io.iss.bits.mrf_idx.foreach(_ := Mux(fire, move_mrf_idx, 0.U))
  io.iss.bits.row_idx.foreach(_ := Mux(fire, move_row_cell, 0.U))
  io.iss.bits.col_idx.foreach(_ := Mux(fire, move_col_cell, 0.U))

  // ----------------------------------------------------------------------
  // Readout tracking: mvout_pipe(p) holds the destination of the item at pipe
  // position p. An item enters at opuMaxWriteDepth less its depth -- in a
  // broadcast array, its cluster row (column) -- is captured as it leaves the
  // array at opuMaxWriteDepth-1, and is written at opuMaxWriteDepth.
  def mvoutPos(a: Int) = a - opuSection(a)
  val mvout_pipe = Reg(Vec(opuMaxWriteDepth+1, UInt(log2Ceil(egsTotal).W)))
  val mvout_col_pipe = Reg(Vec(opuMaxWriteDepth+1, Bool()))
  val mvout_mask_pipe = Reg(Vec(opuMaxWriteDepth+1, UInt(xDim.W)))
  val mvout_valids = RegInit(0.U((opuMaxWriteDepth+1).W))
  mvout_valids := (mvout_valids << 1) | ((fire && do_mvout) << (if (opuSystolic) {
    VecInit((0 until yDim).map(a => mvoutPos(a).U))(move_cluster)
  } else move_cluster))

  io.iss.bits.shift.foreach(_ := false.B)
  io.iss.bits.shift_h.foreach(_ := false.B)
  for (i <- 1 until yDim) {
    when (mvout_valids(i-1)) {
      mvout_pipe(i) := mvout_pipe(i-1)
      mvout_col_pipe(i) := mvout_col_pipe(i-1)
      mvout_mask_pipe(i) := mvout_mask_pipe(i-1)
    }
    io.iss.bits.shift(i) := mvout_valids(i-1) && !mvout_col_pipe(i-1)
    io.iss.bits.shift_h(i) := mvout_valids(i-1) && mvout_col_pipe(i-1)
  }
  // A systolic array's readout pipes don't follow this tracking: a cluster row
  // (column) loads its pipe when a readout of it gets there and shifts on every
  // other cycle, so an element moves on a cluster a cycle from wherever it was
  // loaded. (The scheduler keeps a load from landing on an element.)
  if (opuSystolic) {
    for (i <- 0 until yDim) {
      io.iss.bits.shift(i) := !(fire && do_mvout && !col && move_cluster === i.U)
    }
    for (j <- 0 until xDim) {
      io.iss.bits.shift_h(j) := !(fire && do_mvout && col && move_cluster === j.U)
    }
  }

  for (i <- 0 until yDim) {
    when (fire && do_mvout && i.U === move_cluster) {
      mvout_pipe(mvoutPos(i)) := wvd_eg
      mvout_col_pipe(mvoutPos(i)) := col
      mvout_mask_pipe(mvoutPos(i)) := moveEn(col_idx, tn).asUInt
    }
  }

  for (i <- yDim until opuMaxWriteDepth+1) {
    when (mvout_valids(i-1)) {
      mvout_pipe(i) := mvout_pipe(i-1)
      mvout_col_pipe(i) := mvout_col_pipe(i-1)
      mvout_mask_pipe(i) := mvout_mask_pipe(i-1)
    }
  }
  // When it leave the mvout pipe, then we do the write
  io.write.valid := mvout_valids(opuMaxWriteDepth)
  io.write.bits := mvout_pipe(opuMaxWriteDepth)
  io.write_mask := FillInterleaved(opuParams.cWidth, mvout_mask_pipe(opuMaxWriteDepth))
  io.write_reg_enable := mvout_valids(opuMaxWriteDepth-1)
  io.write_col := mvout_col_pipe(opuMaxWriteDepth-1)

  // clear the wsboard when we do a write
  wsboard_clear := (mvout_valids(opuMaxWriteDepth) << mvout_pipe(opuMaxWriteDepth))

  // keep the array clocked while readouts are in flight
  io.iss.bits.clock_enable := valid || mvout_valids =/= 0.U

  // update counters and release written registers (not on the tail, where a
  // new instruction may be dispatched in the same cycle)
  when (fire && !tail) {
    col_idx := col_idx + 1.U
    wvd_mask := wvd_mask & ~UIntToOH(wvd_eg)
  }
  // every in-flight readout, including the last one, is scoreboarded until written
  when (fire && do_mvout) {
    wsboard_write := UIntToOH(wvd_eg)
  }

  io.busy := valid
  io.head := head
  io.tail := tail

  // +opu_trace=1: a line per cycle holding an instruction, with every reason it didn't issue
  val trace = PlusArg("opu_trace", docstring = "Print per-cycle OPU sequencer and dispatch stall reasons") =/= 0.U
  val trace_cycle = RegInit(0.U(64.W))
  trace_cycle := trace_cycle + 1.U
  when (trace && valid) {
    printf("OPR: c=%d vat=%d tile=%d row=%d col=%d fire=%d waw=%d war=%d mrf_raw=%d pwr_nr=%d sched_nr=%d\n",
      trace_cycle, inst.vat, tile, tss_idx, col_idx, fire, waw_hazard, war_hazard, mrf_raw_hazard,
      do_mvout && !io.pipe_write_req.available, do_mvout && !exu_scheduler.io.reqs(0).available)
  }
}
