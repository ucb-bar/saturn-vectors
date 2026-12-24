package saturn.exu

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config._
import freechips.rocketchip.rocket._
import freechips.rocketchip.util._
import freechips.rocketchip.tile._
import saturn.common._
import saturn.insns._

case class SharedScalarFPFMAFactory(depth: Int) extends FMAFactory {
  def insns = base_insns.map(_.elementWise)
  def generate(implicit p: Parameters) = new SharedScalarElementwiseFPFMA(depth)
}

trait HasSharedFPUIO {
  implicit val p: Parameters
  val io_fp_req = IO(Decoupled(new FPInput()))
  val io_fp_active = IO(Output(Bool()))
  val io_fp_resp = IO(Flipped(Valid(new FPResult())))
}

class SharedScalarElementwiseFPFMA(depth: Int)(implicit p: Parameters) extends PipelinedFunctionalUnit(depth)(p)
    with HasFPUParameters
    with HasSharedFPUIO {

  val supported_insns = SharedScalarFPFMAFactory(depth).insns

  val ctrl = new VectorDecoder(io.iss.op, supported_insns, Seq(
    FPAdd, FPMul, FPSwapVdV2, FPFMACmd, ReadsVD, FPSpecRM, Wide2VD, Wide2VS2, Reduction))

  val vs1_eew = io.iss.op.rvs1_eew
  val vs2_eew = io.iss.op.rvs2_eew
  val vd_eew  = io.iss.op.vd_eew
  val vd_eew64 = io.iss.op.vd_eew64
  val vd_eew32 = io.iss.op.vd_eew32
  val vd_eew16 = io.iss.op.vd_eew16
  val eidx = Mux(io.iss.op.acc, 0.U, io.iss.op.eidx)

  // The request is sent to the scalar FPU in the issue cycle, the same cycle in which
  // `stall` samples `ready`. The FPU may withdraw `ready` in any later cycle (for
  // example when a scalar divide starts), so a request sent from pipe stage 0 could be
  // refused after the micro-op was issued.
  io.stall := !io_fp_req.ready

  io_fp_active := io.pipe.tail.map(_.valid).orR // head is pipe0, issuing the request

  // Create FPInput
  val req = Wire(new FPInput)
  req.ldst := false.B
  req.wen := false.B
  req.ren1 := true.B
  req.ren2 := true.B
  req.ren3 := ctrl.bool(ReadsVD)
  req.swap12 := false.B
  req.swap23 := ctrl.bool(FPAdd) && !ctrl.bool(FPMul)
  req.typeTagIn := Mux(vd_eew64, D, Mux(vd_eew32, S, H))
  req.typeTagOut := Mux(vd_eew64, D, Mux(vd_eew32, S, H))
  req.fromint := false.B
  req.toint := false.B
  req.fastpipe := false.B
  req.fma := true.B
  req.div := false.B
  req.sqrt := false.B
  req.wflags := true.B
  req.vec := true.B
  req.rm := io.iss.op.frm
  req.fmaCmd := ctrl.uint(FPFMACmd)
  req.typ := 0.U
  req.fmt := 0.U

  val active = io.iss.op.wmask.orR
  val rvs2_elem = Mux(active, io.iss.op.rvs2_elem, 0.U)
  val rvs1_elem = Mux(active, io.iss.op.rvs1_elem, 0.U)
  val rvd_elem  = Mux(active, io.iss.op.rvd_elem, 0.U)

  val h_rvs2 = FType.H.recode(rvs2_elem(15,0))
  val h_rvs1 = FType.H.recode(rvs1_elem(15,0))
  val h_rvd = FType.H.recode(rvd_elem(15,0))

  // For widening operations, widen the narrow operands to compute with the scalar FPU
  val h_widen_rvs1 = Module(new hardfloat.RecFNToRecFN(5, 11, 8, 24))
  h_widen_rvs1.io.in := h_rvs1
  h_widen_rvs1.io.roundingMode := io.iss.op.frm
  h_widen_rvs1.io.detectTininess := hardfloat.consts.tininess_afterRounding

  val h_widen_rvs2 = Module(new hardfloat.RecFNToRecFN(5, 11, 8, 24))
  h_widen_rvs2.io.in := h_rvs2
  h_widen_rvs2.io.roundingMode := io.iss.op.frm
  h_widen_rvs2.io.detectTininess := hardfloat.consts.tininess_afterRounding

  val s_rvs2 = FType.S.recode(rvs2_elem(31,0))
  val s_rvs1 = FType.S.recode(rvs1_elem(31,0))
  val s_rvd = FType.S.recode(rvd_elem(31,0))

  // For widening operations, widen the narrow operands to compute with the scalar FPU
  val s_widen_rvs1 = Module(new hardfloat.RecFNToRecFN(8, 24, 11, 53))
  s_widen_rvs1.io.in := s_rvs1
  s_widen_rvs1.io.roundingMode := io.iss.op.frm
  s_widen_rvs1.io.detectTininess := hardfloat.consts.tininess_afterRounding

  val s_widen_rvs2 = Module(new hardfloat.RecFNToRecFN(8, 24, 11, 53))
  s_widen_rvs2.io.in := s_rvs2
  s_widen_rvs2.io.roundingMode := io.iss.op.frm
  s_widen_rvs2.io.detectTininess := hardfloat.consts.tininess_afterRounding

  val d_rvs2 = FType.D.recode(rvs2_elem)
  val d_rvs1 = FType.D.recode(rvs1_elem)
  val d_rvd = FType.D.recode(rvd_elem)

  val rvs2_recoded = Mux(vd_eew64, d_rvs2, Mux(vd_eew32, s_rvs2, h_rvs2))
  val rvs1_recoded = Mux(vd_eew64, d_rvs1, Mux(vd_eew32, s_rvs1, h_rvs1))
  val rvd_recoded = Mux(vd_eew64, d_rvd, Mux(vd_eew32, s_rvd, h_rvd))

  val in1_nv = WireDefault(false.B)
  val in2_nv = WireDefault(false.B)

  // Set req.in1
  when (ctrl.bool(FPSwapVdV2)) {
    req.in1 := rvd_recoded
  } .elsewhen (vs2_eew === 3.U) {
    req.in1 := d_rvs2
  } .elsewhen ((vd_eew === 3.U) && (vs2_eew === 2.U)) {
    req.in1 := s_widen_rvs2.io.out
    in1_nv := s_widen_rvs2.io.exceptionFlags(4)
  } .elsewhen ((vd_eew === 2.U) && (vs2_eew === 1.U)) {
    req.in1 := h_widen_rvs2.io.out
    in1_nv := h_widen_rvs2.io.exceptionFlags(4)
  } .elsewhen (vs2_eew === 2.U) {
    req.in1 := s_rvs2
  } .otherwise {
    req.in1 := h_rvs2
  }

  // Set req.in2
  when (vs1_eew === 3.U) {
    req.in2 := d_rvs1
  } .elsewhen ((vd_eew === 3.U) && (vs1_eew === 2.U) && !io.iss.op.acc) {
    req.in2 := s_widen_rvs1.io.out
    in2_nv := s_widen_rvs1.io.exceptionFlags(4)
  } .elsewhen ((vd_eew === 2.U) && (vs1_eew === 1.U) && !io.iss.op.acc) {
    req.in2 := h_widen_rvs1.io.out
    in2_nv := h_widen_rvs1.io.exceptionFlags(4)
  } .elsewhen (vs1_eew === 2.U) {
    req.in2 := s_rvs1
  } .otherwise {
    req.in2 := h_rvs1
  }

  // Set req.in3
  when (ctrl.bool(FPSwapVdV2)) {
    req.in3 := rvs2_recoded
  } .otherwise {
    req.in3 := rvd_recoded
  }

  io_fp_req.bits := req
  io_fp_req.valid := io.iss.valid
  when (io_fp_req.valid) { assert(io_fp_req.ready) }

  // The response arrives one cycle earlier than the last pipe stage; hold it for one cycle
  require(depth >= 2)
  val fp_resp = Pipe(io_fp_resp)
  when (io.pipe(depth-1).valid) { assert(fp_resp.valid) }
  io.write.valid := io.pipe(depth-1).valid
  io.write.bits.eg := io.pipe(depth-1).bits.wvd_eg
  io.write.bits.mask := FillInterleaved(8, io.pipe(depth-1).bits.wmask)
  io.write.bits.data := Fill(dLenB >> 3, Mux(io.pipe(depth-1).bits.vd_eew === 3.U, FType.D.ieee(fp_resp.bits.data), Mux(io.pipe(depth-1).bits.vd_eew === 2.U,
                        Fill(2, FType.S.ieee(unbox(fp_resp.bits.data, S, Some(FType.S)))), Fill(4, FType.H.ieee(unbox(fp_resp.bits.data, H, Some(FType.H)))))))

  io.set_fflags.valid := io.pipe(depth-1).valid
  io.set_fflags.bits := Pipe(io.iss.valid, io.iss.op.wmask.orR && (in1_nv || in2_nv), depth).bits ## 0.U(4.W)
  io.scalar_write.valid := false.B
  io.scalar_write.bits := DontCare
  io.set_vxsat := false.B
}
