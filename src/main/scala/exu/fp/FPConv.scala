package saturn.exu

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config._
import freechips.rocketchip.rocket._
import freechips.rocketchip.util._
import freechips.rocketchip.tile._
import saturn.common._
import saturn.insns._
import hardfloat._

case class FPConvFactory(mxConversion: Boolean, p3109: Option[P3109Formats]) extends FunctionalUnitFactory {
  def insns = Seq(
    FCVT_SGL.restrictSEW(1,2,3),
    if (mxConversion) FCVT_NRW.restrictSEW(0,1,2) else FCVT_NRW.restrictSEW(1,2),
    FCVT_WID.restrictSEW(0,1,2)
  ).flatten.map(_.pipelined(3))
  def generate(implicit p: Parameters) = new FPConvPipe(mxConversion, p3109)(p)
}

// Fixed depth 3
// s0 - convert to raw/recoded
// s1/s2 - perform conversion
class FPConvBlock(mxConversion: Boolean, p3109: Option[P3109Formats])(implicit p: Parameters) extends CoreModule()(p) with HasFPUParameters {
  val io = IO(new Bundle {
    val valid = Input(Bool())
    val in = Input(UInt(64.W))
    val in_eew = Input(UInt(2.W))
    val widen = Input(Bool())
    val narrow = Input(Bool())
    val signed = Input(Bool())
    val frm = Input(UInt(3.W))
    val i2f = Input(Bool())
    val f2i = Input(Bool())
    val truncating = Input(Bool())
    val rto = Input(Bool())
    val in_altfmt = Input(Bool())
    val sat = Input(Bool())
    // P3109 block builds: a Binary8p1uf scale in the byte of each 8-bit element
    val scale = if (p3109.exists(_.block)) Some(Input(UInt(64.W))) else None

    val out = Output(UInt(64.W))
    val exc = Output(Vec(8, UInt(FPConstants.FLAGS_SZ.W)))
  })

  val use_p3109 = p3109.isDefined
  val use_scale = p3109.exists(_.block)

  def f2raw(t: FType, in: UInt) = rawFloatFromFN(t.exp, t.sig, in)

  def raw2raw(t: FType, in: RawFloat) = {
    val out = WireInit(resizeRawFloat(t.exp, t.sig, in))
    // workaround bug in resizeRawFloat
    when (in.isNaN || in.isInf) {
      out.sExp := ((1 << t.exp) + (1 << (t.exp - 1))).U(t.exp,0).zext
    }
    out
  }
  def raw2rec(t: FType, rawIn: RawFloat) = {
    (rawIn.sign ##
      (Mux(rawIn.isZero, 0.U(3.W), rawIn.sExp(t.exp, t.exp - 2)) |
        Mux(rawIn.isNaN, 1.U, 0.U)) ##
      rawIn.sExp(t.exp - 3, 0) ##
      rawIn.sig(t.sig - 2, 0)
    )
  }

  val s0_out_eew = Mux(io.narrow, io.in_eew - 1.U, Mux(io.widen, io.in_eew + 1.U, io.in_eew))

  val in64 = Seq(io.in)
  val in32 = io.in.asTypeOf(Vec(2, UInt(32.W)))
  val in16 = io.in.asTypeOf(Vec(4, UInt(16.W)))
  val in8 = io.in.asTypeOf(Vec(8, UInt(8.W)))

  val raw64 = VecInit(Seq(f2raw(FType.D, io.in)))
  val raw32 = VecInit(in32.map(u => f2raw(FType.S, u)))
  val raw16 = VecInit(in16.map(u => f2raw(FType.H, u)))
  val rawBF16 = VecInit(in16.map(u => f2raw(MXFType.BF16, u)))
  val raw8 = VecInit(in8.map(u => f2raw(MXFType.E5M3, p3109 match {
    case Some(f) => p3109ToE5M3(u, io.in_altfmt, f)
    case None    => fp8ToE5M3(u, io.in_altfmt)
  })))

  val raw32as64 = VecInit(raw32.map(r => raw2raw(FType.D, r)))
  val raw8as64 = VecInit(raw8.map(r => raw2raw(FType.D, r)))
  val raw8as32 = VecInit(raw8.map(r => raw2raw(FType.S, r)))
  val raw16as32 = VecInit(raw16.map(r => raw2raw(FType.S, r)))
  val raw16as64 = VecInit(raw16.map(r => raw2raw(FType.D, r)))
  val raw8as16 = VecInit(raw8.map(r => raw2raw(FType.H, r)))

  val d2i = Seq(Module(new RecFNToINDynamic(FType.D.exp, FType.D.sig, Seq(16, 32, 64))))
  val s2i = Seq(Module(new RecFNToINDynamic(FType.S.exp, FType.S.sig, Seq(16, 32))))
  val h2i = Seq.fill(2)(Module(new RecFNToINDynamic(FType.H.exp, FType.H.sig, Seq(16))))

  d2i(0).io.in := RegEnable(raw2rec(FType.D,
    Mux(io.in_eew === 3.U, raw64(0), Mux(io.in_eew === 2.U, raw32as64(0), raw16as64(0)))
  ), io.valid)
  s2i(0).io.in := RegEnable(raw2rec(FType.S,
    Mux(io.in_eew === 2.U, raw32(1), raw16as32(2))
  ), io.valid)
  h2i(0).io.in := RegEnable(raw2rec(FType.H, raw16(1)), io.valid)
  h2i(1).io.in := RegEnable(raw2rec(FType.H, raw16(3)), io.valid)

  val s1_out_eew = RegEnable(s0_out_eew, io.valid)
  val s1_altfmt = RegEnable(io.in_altfmt, io.valid)
  val s1_signed = RegEnable(io.signed, io.valid)
  val s1_frm = RegEnable(io.frm, io.valid)
  val s1_truncating = RegEnable(io.truncating, io.valid)
  val s1_rto = RegEnable(io.rto, io.valid)
  val s1_rm = Mux(s1_rto, hardfloat.consts.round_odd, s1_frm)
  val s1_i2f = RegEnable(io.i2f, io.valid)
  val s1_f2i = RegEnable(io.f2i, io.valid)
  val s1_widen = RegEnable(io.widen, io.valid)
  val s1_narrow = RegEnable(io.narrow, io.valid)
  val s1_valid = RegNext(io.valid, false.B)
  val s1_sat = RegNext(io.sat, false.B)

  d2i(0).io.outW := (s1_out_eew === 3.U) ## (s1_out_eew === 2.U) ## (s1_out_eew === 1.U)
  s2i(0).io.outW := (s1_out_eew === 2.U) ## (s1_out_eew === 1.U)
  h2i(0).io.outW := 1.U(1.W)
  h2i(1).io.outW := 1.U(1.W)

  (d2i ++ s2i ++ h2i).foreach { f2i =>
    f2i.io.signedOut := s1_signed
    f2i.io.roundingMode := Mux(s1_truncating, 1.U, s1_frm)
  }

  val i2d = Seq(Module(new hardfloat.INToRecFN(64, FType.D.exp, FType.D.sig)))
  val i2s = Seq(
    Module(new hardfloat.INToRecFN(64, FType.S.exp, FType.S.sig)),
    Module(new hardfloat.INToRecFN(32, FType.S.exp, FType.S.sig))
  )
  val i2h = Seq(
    Module(new hardfloat.INToRecFN(32, FType.H.exp, FType.H.sig)),
    Module(new hardfloat.INToRecFN(16, FType.H.exp, FType.H.sig)),
    Module(new hardfloat.INToRecFN(32, FType.H.exp, FType.H.sig)),
    Module(new hardfloat.INToRecFN(16, FType.H.exp, FType.H.sig))
  )

  def sext(w: Int, in: UInt) = Fill(w - in.getWidth, io.signed && in(in.getWidth-1)) ## in

  i2d(0).io.in := RegEnable(Mux(io.widen, sext(64, in32(0)), in64(0)), io.valid)

  i2s(0).io.in := RegEnable(Mux(io.widen, sext(64, in16(0)), Mux(io.narrow, in64(0), sext(64, in32(0)))), io.valid)
  i2s(1).io.in := RegEnable(Mux(io.widen, sext(32, in16(2)), in32(1)), io.valid)

  i2h(0).io.in := RegEnable(Mux(io.narrow, in32(0), sext(32, in16(0))), io.valid)
  i2h(1).io.in := RegEnable(in16(1), io.valid)
  i2h(2).io.in := RegEnable(Mux(io.narrow, in32(1), sext(32, in16(2))), io.valid)
  i2h(3).io.in := RegEnable(in16(3), io.valid)

  (i2h ++ i2s ++ i2d).foreach { i2f =>
    i2f.io.signedIn := s1_signed
    i2f.io.roundingMode := s1_frm
    i2f.io.detectTininess := hardfloat.consts.tininess_afterRounding
  }

  val scale8 = io.scale.map(_.asTypeOf(Vec(8, UInt(8.W))))

  val fp82bf16 = if (use_scale) Nil else Seq.fill(4)(Module(new hardfloat.RecFNToRecFN(MXFType.E5M3.exp, MXFType.E5M3.sig, MXFType.BF16.exp, MXFType.BF16.sig)))
  val bf162s = Seq.fill(2)(Module(new hardfloat.RecFNToRecFN(MXFType.BF16.exp, MXFType.BF16.sig, FType.S.exp, FType.S.sig)))
  val h2s = Seq.fill(2)(Module(new hardfloat.RecFNToRecFN(FType.H.exp, FType.H.sig, FType.S.exp, FType.S.sig)))
  val s2d = Seq.fill(1)(Module(new hardfloat.RecFNToRecFN(FType.S.exp, FType.S.sig, FType.D.exp, FType.D.sig)))

  val bf162e5m3 = if (use_p3109) Nil else Seq.fill(4)(Module(new hardfloat.RecFNToRecFN(MXFType.BF16.exp, MXFType.BF16.sig, MXFType.E5M3.exp, MXFType.E5M3.sig)))
  val bf162e4m3 = if (use_p3109) Nil else Seq.fill(4)(Module(new hardfloat.RecFNToRecFN(MXFType.BF16.exp, MXFType.BF16.sig, MXFType.E4M3.exp, MXFType.E4M3.sig)))
  val bf162e5m2 = if (use_p3109) Nil else Seq.fill(4)(Module(new hardfloat.RecFNToRecFN(MXFType.BF16.exp, MXFType.BF16.sig, MXFType.E5M2.exp, MXFType.E5M2.sig)))
  val s2bf16 = Seq.fill(2)(Module(new hardfloat.RecFNToRecFN(FType.S.exp, FType.S.sig, MXFType.BF16.exp, MXFType.BF16.sig)))
  val s2h = Seq.fill(2)(Module(new hardfloat.RecFNToRecFN(FType.S.exp, FType.S.sig, FType.H.exp, FType.H.sig)))
  val d2s = Seq.fill(1)(Module(new hardfloat.RecFNToRecFN(FType.D.exp, FType.D.sig, FType.S.exp, FType.S.sig)))

  if (!use_scale) {
    fp82bf16(0).io.in := RegEnable(raw2rec(MXFType.E5M3, raw8(0)), io.valid)
    fp82bf16(1).io.in := RegEnable(raw2rec(MXFType.E5M3, raw8(2)), io.valid)
    fp82bf16(2).io.in := RegEnable(raw2rec(MXFType.E5M3, raw8(4)), io.valid)
    fp82bf16(3).io.in := RegEnable(raw2rec(MXFType.E5M3, raw8(6)), io.valid)
  }

  // P3109 ConvertFromBlock (5.5.1): widen to BF16's exponent range, apply the
  // scale, and round, as the scaled value can overflow or underflow BF16
  val fp82bf16_blk = if (use_scale) Seq.fill(4)(Module(new hardfloat.RoundAnyRawFNToRecFN(MXFType.BF16.exp, MXFType.BF16.sig, MXFType.BF16.exp, MXFType.BF16.sig, hardfloat.consts.flRoundOpt_sigMSBitAlwaysZero))) else Nil
  fp82bf16_blk.zipWithIndex.foreach { case (f, i) =>
    f.io.in := RegEnable(P3109Scale.decode(raw2raw(MXFType.BF16, raw8(2*i)), scale8.get(2*i)), io.valid)
    f.io.invalidExc := false.B // P3109's only NaN is quiet
    f.io.infiniteExc := false.B
    f.io.roundingMode := s1_frm
    f.io.detectTininess := hardfloat.consts.tininess_afterRounding
  }
  bf162s(0).io.in := RegEnable(raw2rec(MXFType.BF16, rawBF16(0)), io.valid)
  bf162s(1).io.in := RegEnable(raw2rec(MXFType.BF16, rawBF16(2)), io.valid)
  h2s(0).io.in := RegEnable(raw2rec(FType.H, raw16(0)), io.valid)
  h2s(1).io.in := RegEnable(raw2rec(FType.H, raw16(2)), io.valid)
  s2d(0).io.in := RegEnable(raw2rec(FType.S, raw32(0)), io.valid)

  if (!use_p3109) {
    bf162e5m3(0).io.in := RegEnable(raw2rec(MXFType.BF16, rawBF16(0)), io.valid)
    bf162e5m3(1).io.in := RegEnable(raw2rec(MXFType.BF16, rawBF16(1)), io.valid)
    bf162e5m3(2).io.in := RegEnable(raw2rec(MXFType.BF16, rawBF16(2)), io.valid)
    bf162e5m3(3).io.in := RegEnable(raw2rec(MXFType.BF16, rawBF16(3)), io.valid)
    bf162e4m3(0).io.in := RegEnable(raw2rec(MXFType.BF16, rawBF16(0)), io.valid)
    bf162e4m3(1).io.in := RegEnable(raw2rec(MXFType.BF16, rawBF16(1)), io.valid)
    bf162e4m3(2).io.in := RegEnable(raw2rec(MXFType.BF16, rawBF16(2)), io.valid)
    bf162e4m3(3).io.in := RegEnable(raw2rec(MXFType.BF16, rawBF16(3)), io.valid)
    bf162e5m2(0).io.in := RegEnable(raw2rec(MXFType.BF16, rawBF16(0)), io.valid)
    bf162e5m2(1).io.in := RegEnable(raw2rec(MXFType.BF16, rawBF16(1)), io.valid)
    bf162e5m2(2).io.in := RegEnable(raw2rec(MXFType.BF16, rawBF16(2)), io.valid)
    bf162e5m2(3).io.in := RegEnable(raw2rec(MXFType.BF16, rawBF16(3)), io.valid)
  }
  s2bf16(0).io.in := RegEnable(raw2rec(FType.S, raw32(0)), io.valid)
  s2bf16(1).io.in := RegEnable(raw2rec(FType.S, raw32(1)), io.valid)
  s2h(0).io.in := RegEnable(raw2rec(FType.S, raw32(0)), io.valid)
  s2h(1).io.in := RegEnable(raw2rec(FType.S, raw32(1)), io.valid)
  d2s(0).io.in := RegEnable(raw2rec(FType.D, raw64(0)), io.valid)

  (fp82bf16 ++ bf162s ++ h2s ++ s2d ++ bf162e5m3 ++ bf162e4m3 ++ bf162e5m2 ++ s2bf16 ++ s2h ++ d2s).foreach { f2f =>
    f2f.io.roundingMode := s1_frm
    f2f.io.detectTininess := hardfloat.consts.tininess_afterRounding
  }
  (bf162e5m3 ++ bf162e4m3 ++ bf162e5m2 ++ s2bf16 ++ s2h ++ d2s).foreach { f2f =>
    f2f.io.roundingMode := s1_rm
  }

  // P3109 narrowing. ConvertToBlock (5.5.2) removes the scale first; invalid
  // comes from the operand, not the scaled value.
  val bf162p3109 = if (use_p3109) Seq.fill(4)(Module(new P3109Rounder(MXFType.BF16.exp, MXFType.BF16.sig, p3109.get, sigMSBitAlwaysZero = true))) else Nil
  bf162p3109.zipWithIndex.foreach { case (f, i) =>
    f.io.in := RegEnable(if (use_scale) P3109Scale.project(rawBF16(i), scale8.get(2*i)) else rawBF16(i), io.valid)
    f.io.invalidExc := RegEnable(hardfloat.isSigNaNRawFloat(rawBF16(i)), io.valid)
    f.io.altfmt := s1_altfmt
    f.io.roundingMode := s1_rm
    f.io.sat := s1_sat
  }

  val out = WireInit(0.U(64.W))
  val exc = WireInit(0.U.asTypeOf(Vec(8, UInt(FPConstants.FLAGS_SZ.W))))

  io.out := out
  io.exc := exc

  def toExc(iFlags: UInt) = Cat(iFlags(2,1).orR, 0.U(3.W), iFlags(0))

  val i2d_out = i2d.map(f => RegEnable(FType.D.ieee(f.io.out), s1_valid))
  val i2s_out = i2s.map(f => RegEnable(FType.S.ieee(f.io.out), s1_valid))
  val i2h_out = i2h.map(f => RegEnable(FType.H.ieee(f.io.out), s1_valid))
  val i2d_exc = i2d.map(f => RegEnable(f.io.exceptionFlags, s1_valid))
  val i2s_exc = i2s.map(f => RegEnable(f.io.exceptionFlags, s1_valid))
  val i2h_exc = i2h.map(f => RegEnable(f.io.exceptionFlags, s1_valid))

  val d2i_out = d2i.map(f => RegEnable(f.io.out, s1_valid))
  val s2i_out = s2i.map(f => RegEnable(f.io.out, s1_valid))
  val h2i_out = h2i.map(f => RegEnable(f.io.out, s1_valid))
  val d2i_exc = d2i.map(f => RegEnable(toExc(f.io.intExceptionFlags), s1_valid))
  val s2i_exc = s2i.map(f => RegEnable(toExc(f.io.intExceptionFlags), s1_valid))
  val h2i_exc = h2i.map(f => RegEnable(toExc(f.io.intExceptionFlags), s1_valid))

  // P3109 has one zero, encoded in BF16 as +0 (Interim Report v4.0.3, 4.8.2).
  // Only a scaled conversion can produce -0, from a zero scale or underflow;
  // without one, an 8-bit value converts exactly and its zero is +0.
  val fp82bf16_out = (if (use_scale) fp82bf16_blk.map(_.io.out) else fp82bf16.map(_.io.out))
    .map(o => MXFType.BF16.ieee(o))
    .map(o => if (use_scale) Mux(o(14, 0) === 0.U, 0.U(16.W), o) else o)
    .map(o => RegEnable(o, s1_valid))
  val bf162s_out = bf162s.map(f => RegEnable(FType.S.ieee(f.io.out), s1_valid))
  val h2s_out = h2s.map(f => RegEnable(FType.S.ieee(f.io.out), s1_valid))
  val s2d_out = s2d.map(f => RegEnable(FType.D.ieee(f.io.out), s1_valid))

  val bf162e5m2_out = bf162e5m2.map(f => RegEnable(saturateE5M2(MXFType.E5M2.ieee(f.io.out), s1_sat), s1_valid))
  val bf162e4m3_out = bf162e5m3.zip(bf162e4m3).map(f => RegEnable(assembleOFPE4M3(MXFType.E5M3.ieee(f._1.io.out), MXFType.E4M3.ieee(f._2.io.out), s1_sat, s1_rm), s1_valid))
  val bf162p3109_out = bf162p3109.map(f => RegEnable(f.io.out, s1_valid))
  val s2bf16_out = s2bf16.map(f => RegEnable(MXFType.BF16.ieee(f.io.out), s1_valid))
  val s2h_out = s2h.map(f => RegEnable(FType.H.ieee(f.io.out), s1_valid))
  val d2s_out = d2s.map(f => RegEnable(FType.S.ieee(f.io.out), s1_valid))

  val fp82bf16_exc = (if (use_scale) fp82bf16_blk.map(_.io.exceptionFlags) else fp82bf16.map(_.io.exceptionFlags))
    .map(e => RegEnable(e, s1_valid))
  val bf162s_exc = bf162s.map(f => RegEnable(f.io.exceptionFlags, s1_valid))
  val h2s_exc = h2s.map(f => RegEnable(f.io.exceptionFlags, s1_valid))
  val s2d_exc = s2d.map(f => RegEnable(f.io.exceptionFlags, s1_valid))

  val bf162e5m2_exc = bf162e5m2.map(f => RegEnable(f.io.exceptionFlags, s1_valid))
  val bf162e4m3_exc = bf162e5m3.zip(bf162e4m3).map(f => RegEnable(assembleOFPE4M3.flags(MXFType.E5M3.ieee(f._1.io.out), f._1.io.exceptionFlags, f._2.io.exceptionFlags), s1_valid))
  val bf162p3109_exc = bf162p3109.map(f => RegEnable(f.io.exceptionFlags, s1_valid))
  val s2bf16_exc = s2bf16.map(f => RegEnable(f.io.exceptionFlags, s1_valid))
  val s2h_exc = s2h.map(f => RegEnable(f.io.exceptionFlags, s1_valid))
  val d2s_exc = d2s.map(f => RegEnable(f.io.exceptionFlags, s1_valid))

  val s2_i2f = RegEnable(s1_i2f, s1_valid)
  val s2_f2i = RegEnable(s1_f2i, s1_valid)
  val s2_widen = RegEnable(s1_widen, s1_valid)
  val s2_narrow = RegEnable(s1_narrow, s1_valid)
  val s2_out_eew = RegEnable(s1_out_eew, s1_valid)
  val s2_altfmt = RegEnable(s1_altfmt, s1_valid)

  when (s2_i2f) {
    when (s2_out_eew === 3.U) {
      out := VecInit(i2d_out).asUInt
      exc := VecInit.fill(8)(i2d_exc(0))
    }
    when (s2_out_eew === 2.U) {
      out := VecInit(i2s_out).asUInt
      for (i <- 0 until 8) { exc(i) := i2s_exc(i/4) }
    }
    when (s2_out_eew === 1.U) {
      out := VecInit(i2h_out).asUInt
      for (i <- 0 until 8) { exc(i) := i2h_exc(i/2) }
    }
  } .elsewhen (s2_f2i) {
    when (s2_out_eew === 3.U) {
      out := d2i_out(0)
      exc := VecInit.fill(8)(d2i_exc(0))
    }
    when (s2_out_eew === 2.U) {
      out := s2i_out(0)(31,0) ## d2i_out(0)(31,0)
      exc := VecInit(Seq.fill(4)(d2i_exc(0)) ++ Seq.fill(4)(s2i_exc(0)))
    }
    when (s2_out_eew === 1.U) {
      out := h2i_out(1)(15,0) ## s2i_out(0)(15,0) ## h2i_out(0)(15,0) ## d2i_out(0)(15,0)
      exc := VecInit(Seq.fill(2)(d2i_exc(0)) ++ Seq.fill(2)(h2i_exc(0)) ++ Seq.fill(2)(s2i_exc(0)) ++ Seq.fill(2)(h2i_exc(1)))
    }
  } .otherwise {
    when (s2_widen && !s2_narrow && s2_out_eew === 3.U) {
      out := s2d_out(0)
      exc := VecInit.fill(8)(s2d_exc(0))
    }
    when (s2_widen && !s2_narrow && s2_out_eew === 2.U) {
      if (mxConversion) {
        out := Mux(s2_altfmt, VecInit(bf162s_out).asUInt, VecInit(h2s_out).asUInt)
        for (i <- 0 until 8) { exc(i) := Mux(s2_altfmt, bf162s_exc(i/4), h2s_exc(i/4)) }
      } else {
        out := VecInit(h2s_out).asUInt
        for (i <- 0 until 8) { exc(i) := h2s_exc(i/4) }
      }
    }
    if (mxConversion) {
      when (s2_widen && !s2_narrow && s2_out_eew === 1.U) {
        out := VecInit(fp82bf16_out).asUInt
        for (i <- 0 until 8) { exc(i) := fp82bf16_exc(i/2) }
      }
    }

    when (s2_narrow && s2_out_eew === 2.U) {
      out := d2s_out(0)
      exc := VecInit.fill(8)(d2s_exc(0))
    }
    when (s2_narrow && s2_out_eew === 1.U) {
      if (mxConversion) {
        out := VecInit(s2h_out.zip(s2bf16_out).map(o => 0.U(16.W) ## Mux(s2_altfmt, o._2, o._1))).asUInt
        for (i <- 0 until 8) { exc(i) := Mux(s2_altfmt, s2bf16_exc(i/4), s2h_exc(i/4)) }
      } else {
        out := VecInit(s2h_out.map(o => 0.U(16.W) ## o)).asUInt
        for (i <- 0 until 8) { exc(i) := s2h_exc(i/4) }
      }
    }
    if (mxConversion) {
      when (s2_narrow && s2_out_eew === 0.U) {
        if (use_p3109) {
          out := VecInit(bf162p3109_out.map(o => 0.U(8.W) ## o)).asUInt
          for (i <- 0 until 8) { exc(i) := bf162p3109_exc(i/2) }
        } else {
          out := VecInit(bf162e4m3_out.zip(bf162e5m2_out).map(o => 0.U(8.W) ## Mux(s2_altfmt, o._2, o._1))).asUInt
          for (i <- 0 until 8) { exc(i) := Mux(s2_altfmt, bf162e5m2_exc(i/2), bf162e4m3_exc(i/2)) }
        }
      }
    }
  }
}

class FPConvPipe(mxConversion: Boolean, p3109: Option[P3109Formats])(implicit p: Parameters) extends PipelinedFunctionalUnit(3)(p) with HasFPUParameters {
  val supported_insns = FPConvFactory(mxConversion, p3109).insns

  io.set_vxsat := false.B
  io.stall := false.B

  val rs1 = io.pipe(0).bits.rs1
  val ctrl_widen = rs1(3)
  val ctrl_narrow = rs1(4)
  val ctrl_signed = rs1(0)
  val ctrl_bf16 = rs1(3, 2) === "b11".U && rs1(0)
  val ctrl_i2f = !rs1(2) && rs1(1)
  val ctrl_f2i = ((!rs1(2) && !rs1(1)) || (rs1(2) && rs1(1))) && !ctrl_bf16
  val ctrl_truncating = rs1(2) && rs1(1)
  val ctrl_round_to_odd = rs1(0) && !ctrl_bf16
  val ctrl_sat = ctrl_bf16 && rs1(1)

  val rvs2_data = io.pipe(0).bits.rvs2_data
  val vd_eew = io.pipe(0).bits.vd_eew
  val altfmt = io.pipe(0).bits.altfmt
  val rvs2_eew = io.pipe(0).bits.rvs2_eew

  val hi = (io.pipe(0).bits.eidx >> (dLenOffBits.U - vd_eew))(0)
  val expanded_rvs2_data = narrow2_expand(rvs2_data.asTypeOf(Vec(dLenB, UInt(8.W))), rvs2_eew,
    hi, false.B).asUInt

  // Scaled mode: P3109 ConvertFromBlock (vfwcvtbf16.f.f.v, scales of vs2) and
  // ConvertToBlock (vfncvtbf16[.sat].f.f.w, scales of vd). Either converts the
  // 8 elements eidx + k, k < dLenB/2, in 16-bit slots; slot k gets scale byte
  // (eidx + k) >> log2(E) in its low byte, where FPConvBlock reads it
  // (scale8(2*i)). Any other conversion, and any unscaled instruction, gets
  // scale 2^0 (code 128).
  val scale_in = if (p3109.exists(_.block)) {
    val bits = io.pipe(0).bits
    def gather(sc: UInt) = VecInit(Seq.tabulate(dLenB / 2) { k =>
      0.U(8.W) ## extractElem(sc, 0.U, (bits.eidx + k.U) >> bits.scale_lg.get)(7, 0)
    }).asUInt
    Some(Mux(bits.scaled_vs2.get, gather(bits.rvs2_scale.get),
      Mux(bits.scaled_vd.get, gather(bits.rvd_scale.get), Fill(dLenB, 128.U(8.W)))))
  } else None

  val conv_blocks = Seq.fill(dLen/64) { Module(new FPConvBlock(mxConversion, p3109)) }
  conv_blocks.zipWithIndex.foreach { case (c,i) =>
    c.io.valid := io.pipe(0).valid
    c.io.in := Mux(ctrl_widen && !ctrl_narrow,
      expanded_rvs2_data,
      rvs2_data)((i*64)+63,i*64)

    c.io.in_eew := rvs2_eew
    c.io.in_altfmt := Mux(ctrl_bf16 && Mux(ctrl_narrow, vd_eew === 1.U, rvs2_eew === 1.U), 1.U, altfmt) // Special case for vfwcvtbf16.f.f.w and vfncvtbf16.f.f.w
    c.io.widen := ctrl_widen
    c.io.narrow := ctrl_narrow
    c.io.signed := ctrl_signed
    c.io.frm := io.pipe(0).bits.frm
    c.io.i2f := ctrl_i2f
    c.io.f2i := ctrl_f2i
    c.io.truncating := ctrl_truncating
    c.io.rto := ctrl_round_to_odd
    c.io.sat := ctrl_sat
    c.io.scale.foreach(_ := scale_in.get((i*64)+63, i*64))
  }

  val out = Wire(UInt(dLen.W))
  val exc = Wire(Vec(dLenB, UInt(FPConstants.FLAGS_SZ.W)))

  val s2_ctrl_narrow = io.pipe(2).bits.rs1(4)
  val s2_vd_eew = io.pipe(2).bits.vd_eew
  when (s2_ctrl_narrow) {
    val bits = VecInit(conv_blocks.map(_.io.out)).asUInt
    val out8  = VecInit(bits.asTypeOf(Vec(dLenB     , UInt( 8.W))).grouped(2).map(_.head).toSeq).asUInt
    val out16 = VecInit(bits.asTypeOf(Vec(dLenB >> 1, UInt(16.W))).grouped(2).map(_.head).toSeq).asUInt
    val out32 = VecInit(bits.asTypeOf(Vec(dLenB >> 2, UInt(32.W))).grouped(2).map(_.head).toSeq).asUInt
    out := Fill(2, Mux1H(Seq(
      (s2_vd_eew === 0.U) -> out8,
      (s2_vd_eew === 1.U) -> out16,
      (s2_vd_eew === 2.U) -> out32
    )))
    val excs = VecInit(conv_blocks.map(_.io.exc).flatten)
    val exc_out = Mux1H(Seq(
      (s2_vd_eew === 0.U) -> VecInit(excs.grouped(2).map(_.take(1)).flatten.toSeq),
      (s2_vd_eew === 1.U) -> VecInit(excs.grouped(4).map(_.take(2)).flatten.toSeq),
      (s2_vd_eew === 2.U) -> VecInit(excs.grouped(8).map(_.take(4)).flatten.toSeq),
    ))

    exc := VecInit(Seq(exc_out, exc_out).flatten)
  } .otherwise {
    out := VecInit(conv_blocks.map(_.io.out)).asUInt
    exc := VecInit(conv_blocks.map(_.io.exc).flatten)
  }



  io.write.valid := io.pipe(depth-1).valid
  io.write.bits.eg := io.pipe(depth-1).bits.wvd_eg
  io.write.bits.mask := FillInterleaved(8, io.pipe(depth-1).bits.wmask)
  io.write.bits.data := out

  io.set_fflags.valid := io.write.valid
  io.set_fflags.bits := (0 until dLenB).map { i => Mux(io.pipe(depth-1).bits.wmask(i), exc(i), 0.U) }.reduce(_|_)
  io.scalar_write.valid := false.B
  io.scalar_write.bits := DontCare
}
