package saturn.common

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config._
import freechips.rocketchip.rocket._
import freechips.rocketchip.util._
import freechips.rocketchip.tile._
import freechips.rocketchip.diplomacy.{BufferParams}
import saturn.exu._
import saturn.insns.{FUSel, F3}

object VectorParams {

  // minParams:
  // For a very small area-efficient vector unit with iterative
  // and element-wise functional units
  def minParams = VectorParams()

  // refParams
  // For a standard modestly capable small vector unit with
  // SIMD functional units
  def refParams = minParams.copy(
    vlrobEntries = 4,
    vlissqEntries = 3,
    vsissqEntries = 3,
    vxissqEntries = 3,
    vpissqEntries = 1,
    vatSz = 5,
    useSegmentedIMul = true,
    doubleBufferSegments = true,
    useScalarFPFMA = false,
    useSegmentedFPFMA = true,
    vrfBanking = 4,
    useMxFPFMA = true,
    useMxConversion = true,
    issStructure = VectorIssueStructure.Shared
  )

  // dspParams
  // For a wide high-performance vector unit with multi-issue
  def dspParams = refParams.copy(
    issStructure = VectorIssueStructure.Split
  )

  // genParams:
  // For a vector unit that performs better on less-optimized
  // code sequences
  def genParams = dspParams.copy(
    issStructure = VectorIssueStructure.Split,
    vlifqEntries = 16,
    vlrobEntries = 16,
    vliqEntries = 4,
    vsiqEntries = 6
  )

  // mxParams:
  // For a vector unit that can handle BF16 and OFP8
  def mxParams = genParams.copy(
    useMxFPFMA = true,
    useMxConversion = true,
  )

  // p3109Params:
  // Same as mxParams, with IEEE P3109 binary8p4/binary8p3 in place of OCP FP8
  def p3109Params = mxParams.copy(
    p3109 = Some(P3109Formats())
  )

  // p3109FiniteParams:
  // Same as p3109Params, both formats in the finite domain (no infinities)
  def p3109FiniteParams = p3109Params.copy(
    p3109 = Some(P3109Formats(p4 = P3109Domain.Finite, p3 = P3109Domain.Finite))
  )

  // p3109BlockParams:
  // Same as p3109Params, with scaled mode (vtype bit 11, log2 of the elements
  // per scale byte in bits 14:12, VTypeFmtBits = 6): in FPConv and the FMA, an
  // 8-bit operand in vN is a block whose Binary8p1uf scales are in vN+1
  // (docs/scaled-mode.md).
  def p3109BlockParams = p3109Params.copy(
    p3109 = Some(P3109Formats(block = true))
  )

  // p3109BlockFiniteParams:
  // Same as p3109BlockParams, both formats in the finite domain
  def p3109BlockFiniteParams = p3109BlockParams.copy(
    p3109 = Some(P3109Formats(p4 = P3109Domain.Finite, p3 = P3109Domain.Finite, block = true))
  )

  def opuParams = genParams.copy(
    vliqEntries = 8, // beef this up since OPU tends to be used with LMUL=1
    vlissqEntries = 6,
    useOpu = true
  )

  def opuMxParams = mxParams.copy(
    vliqEntries = 8,
    vlissqEntries = 6,
    useMxOPU = true,
    useOpu = true
  )

  // opuP3109Params:
  // Same as opuMxParams, with IEEE P3109 binary8p4/binary8p3 in place of OCP FP8
  def opuP3109Params = opuMxParams.copy(
    p3109 = Some(P3109Formats())
  )

  // opuP3109BlockParams:
  // Same as opuP3109Params, with scaled mode in FPConv, the FMA and the OPU
  // (OPFMACC in scaled mode is OPFMACC.S; docs/scaled-mode.md)
  def opuP3109BlockParams = opuP3109Params.copy(
    p3109 = Some(P3109Formats(block = true))
  )

  // opuP3109FiniteParams:
  // Same as opuP3109Params, both formats in the finite domain
  def opuP3109FiniteParams = opuMxParams.copy(
    p3109 = Some(P3109Formats(p4 = P3109Domain.Finite, p3 = P3109Domain.Finite))
  )

  // opuP3109FP4Params:
  // Same as opuP3109Params, with P3109 Binary4p2sf (FP4) in the OPU
  def opuP3109FP4Params = opuP3109Params.copy(
    opuFP4 = true
  )

  // multiFMAParams:
  // Provides a second sequencer and set of functional units for FMA operations
  def multiFMAParams = genParams.copy(
    issStructure = VectorIssueStructure.MultiFMA
  )

  // multiALUParams:
  // Provides a second sequencer and set of functional units for integer ALU operations
  def multiALUParams = genParams.copy(
    issStructure = VectorIssueStructure.MultiALU
  )

  // multiMACParams:
  // Provides a second sequencer and set of functional units for integer ALU+MAC operations
  def multiMACParams = genParams.copy(
    issStructure = VectorIssueStructure.MultiMAC
  )

  // dmaParams:
  // For a vector unit that only does memcpys, and no arithmetic
  def dmaParams = VectorParams(
    vdqEntries = 2,
    vliqEntries = 4,
    vsiqEntries = 4,
    vlifqEntries = 32,
    vlrobEntries = 4,
    vsifqEntries = 32,
    vlissqEntries = 2,
    vsissqEntries = 1,
    vrfBanking = 1,
    useIterativeIMul = true
  )

  // The parameters below are approximations

  // hwaParams
  // For a vector unit with limited sequencer slots akin to Hwacha
  def hwaParams = genParams.copy(
    vatSz = 3, // 8 mseq Entries
    vdqEntries = 1,
    vlissqEntries = 8,
    vsissqEntries = 8,
    vxissqEntries = 8,
    vpissqEntries = 8,
    hwachaLimiter = Some(8), // sequencer slots
  )

  // lgvParams
  // For a vector unit with very long vector lengths
  def lgvParams = VectorParams(
    vatSz = 5,
    vlifqEntries = 32,
    vsifqEntries = 32,
    vlrobEntries = 32,
    vlissqEntries = 8,
    vsissqEntries = 8,
    vxissqEntries = 8,
    vpissqEntries = 8,
    useSegmentedIMul = true,
    useScalarFPFMA = false,
    vrfBanking = 4,
    issStructure = VectorIssueStructure.Split
  )
}

case class VXSequencerParams(
  name: String,
  fus: Seq[FunctionalUnitFactory]
) {
  def insns = fus.zipWithIndex.map { case (fu, i) =>
    fu.insns.map(_.append(FUSel(fus.size)((1 << i).U)))
  }.flatten
}

case class VXIssuePathParams(
  name: String,
  depth: Int,
  seqs: Seq[VXSequencerParams]
) {
  def insns = seqs.map(_.insns).flatten
}

object VXFunctionalUnitGroups {
  def integerALUs = Seq(
    IntegerPipeFactory,
    ShiftPipeFactory,
    BitwisePipeFactory,
    MaskUnitFactory(2),
    BitmanipPipeFactory
  )
  def integerFUs(idivDoesImul: Boolean = false) = integerALUs ++ Seq(
    IntegerDivideFactory(idivDoesImul),
    PermuteUnitFactory,
  )
  def integerMAC(pipeDepth: Int, useSegmented: Boolean) = Seq(
    IntegerMultiplyFactory(pipeDepth, useSegmented)
  )

  def sharedFPFMA(pipeDepth: Int) = Seq(
    SharedScalarFPFMAFactory(pipeDepth)
  )
  def fpFMA(pipeDepth: Int, elementwiseFP64: Boolean, segmentedFPFMA: Boolean, useMxFPFMA: Boolean, p3109: Option[P3109Formats]) = Seq(
    SIMDFPFMAFactory(pipeDepth, elementwiseFP64, segmentedFPFMA, useMxFPFMA, p3109)
  )
  def fpMisc(useMxConversion: Boolean, p3109: Option[P3109Formats]) = Seq(
    FPDivSqrtFactory,
    FPCmpFactory,
    FPConvFactory(useMxConversion, p3109)
  )

  def allFPFUs(fmaPipeDepth: Int, useScalarFPFMA: Boolean, elementwiseFP64: Boolean, segmentedFPFMA: Boolean, useMxFPFMA: Boolean, useMxConversion: Boolean, p3109: Option[P3109Formats], vectorFP: Boolean = true) = {
    require(!(useScalarFPFMA && useMxFPFMA))
    if (!vectorFP) Seq() else (
      (if (useScalarFPFMA) sharedFPFMA(fmaPipeDepth) else fpFMA(fmaPipeDepth, elementwiseFP64, segmentedFPFMA, useMxFPFMA, p3109)) ++
      fpMisc(useMxConversion, p3109)
    )
  }
}

sealed trait VectorIssueStructure {
  def generate(params: VectorParams): Seq[VXIssuePathParams]
}

object VectorIssueStructure {
  import VXFunctionalUnitGroups._

  case object Unified extends VectorIssueStructure {
    def generate(params: VectorParams) = {
      val fp_int_path = VXIssuePathParams(
        name = "fp_int",
        depth = params.vxissqEntries,
        seqs = Seq(
          VXSequencerParams("fp_int", (
            integerFUs(params.useIterativeIMul) ++
            (if (params.useIterativeIMul) Nil else integerMAC(params.imaPipeDepth, params.useSegmentedIMul)) ++
            allFPFUs(params.fmaPipeDepth, params.useScalarFPFMA, params.useElementwiseFP64, params.useSegmentedFPFMA, params.useMxFPFMA, params.useMxConversion, params.p3109, params.useVectorFP)
          ))
        )
      )
      Seq(fp_int_path)
    }
  }

  case object Shared extends VectorIssueStructure {
    def generate(params: VectorParams) = {
      val fp_int_path = VXIssuePathParams(
        name = "fp_int",
        depth = params.vxissqEntries,
        seqs = Seq(
          VXSequencerParams("int", integerFUs(params.useIterativeIMul)),
          VXSequencerParams("fp",
            allFPFUs(params.fmaPipeDepth, params.useScalarFPFMA, params.useElementwiseFP64, params.useSegmentedFPFMA, params.useMxFPFMA, params.useMxConversion, params.p3109, params.useVectorFP) ++
            (if (params.useIterativeIMul) Nil else integerMAC(params.imaPipeDepth, params.useSegmentedIMul))
          )
        )
      )
      Seq(fp_int_path)
    }
  }

  case object Split extends VectorIssueStructure {
    def generate(params: VectorParams) = {
      val int_path = VXIssuePathParams(
        name = "int",
        depth = params.vxissqEntries,
        seqs = Seq(
          VXSequencerParams("int", integerFUs(params.useIterativeIMul))
        )
      )
      val fp_path = VXIssuePathParams(
        name = "fp",
        depth = params.vxissqEntries,
        seqs = Seq(
          VXSequencerParams("fp",
            allFPFUs(params.fmaPipeDepth, params.useScalarFPFMA, params.useElementwiseFP64, params.useSegmentedFPFMA, params.useMxFPFMA, params.useMxConversion, params.p3109, params.useVectorFP) ++
            (if (params.useIterativeIMul) Nil else integerMAC(params.imaPipeDepth, params.useSegmentedIMul))
          )
        )
      )
      Seq(int_path, fp_path)
    }
  }

  case object MultiFMA extends VectorIssueStructure {
    def generate(params: VectorParams) = {
      require(!params.useScalarFPFMA)
      // The "fp1" sequencer calls fpFMA directly, so the allFPFUs guard does not reach it.
      require(params.useVectorFP, "MultiFMA is incompatible with useVectorFP = false")
      val int_path = VXIssuePathParams(
        name = "int",
        depth = params.vxissqEntries,
        seqs = Seq(
          VXSequencerParams("int", integerFUs(params.useIterativeIMul))
        )
      )
      val fp_path = VXIssuePathParams(
        name = "fp",
        depth = params.vxissqEntries,
        seqs = Seq(
          VXSequencerParams("fp0",
            allFPFUs(params.fmaPipeDepth, params.useScalarFPFMA, params.useElementwiseFP64, params.useSegmentedFPFMA, params.useMxFPFMA, params.useMxConversion, params.p3109, params.useVectorFP) ++
            (if (params.useIterativeIMul) Nil else integerMAC(params.imaPipeDepth, params.useSegmentedIMul))
          ),
          VXSequencerParams("fp1", fpFMA(params.fmaPipeDepth, params.useElementwiseFP64, params.useSegmentedFPFMA, params.useMxFPFMA, params.p3109))
        )
      )
      Seq(int_path, fp_path)
    }
  }

  case object MultiALU extends VectorIssueStructure {
    def generate(params: VectorParams) = {
      require(!params.useIterativeIMul && params.useSegmentedIMul)
      val int_path = VXIssuePathParams(
        name = "int",
        depth = params.vxissqEntries,
        seqs = Seq(
          VXSequencerParams("int0", integerFUs(false) ++ integerMAC(params.imaPipeDepth, true)),
          VXSequencerParams("int1", integerALUs)
        )
      )
      val fp_path = VXIssuePathParams(
        name = "fp",
        depth = params.vxissqEntries,
        seqs = Seq(
          VXSequencerParams("fp", allFPFUs(params.fmaPipeDepth, params.useScalarFPFMA, params.useElementwiseFP64, params.useSegmentedFPFMA, params.useMxFPFMA, params.useMxConversion, params.p3109, params.useVectorFP))
        )
      )
      // Unlike Unified/Shared/Split, integerMAC does not share this sequencer, so without the FP
      // units it would be empty and fail elaboration.
      Seq(int_path) ++ (if (params.useVectorFP) Seq(fp_path) else Nil)
    }
  }

  case object MultiMAC extends VectorIssueStructure {
    def generate(params: VectorParams) = {
      require(!params.useIterativeIMul && params.useSegmentedIMul)
      val int_path = VXIssuePathParams(
        name = "int",
        depth = params.vxissqEntries,
        seqs = Seq(
          VXSequencerParams("int0", integerFUs(false) ++ integerMAC(params.imaPipeDepth, true)),
          VXSequencerParams("int1", integerALUs ++ integerMAC(params.imaPipeDepth, true))
        )
      )
      val fp_path = VXIssuePathParams(
        name = "fp",
        depth = params.vxissqEntries,
        seqs = Seq(
          VXSequencerParams("fp", allFPFUs(params.fmaPipeDepth, params.useScalarFPFMA, params.useElementwiseFP64, params.useSegmentedFPFMA, params.useMxFPFMA, params.useMxConversion, params.p3109, params.useVectorFP))
        )
      )
      // Unlike Unified/Shared/Split, integerMAC does not share this sequencer, so without the FP
      // units it would be empty and fail elaboration.
      Seq(int_path) ++ (if (params.useVectorFP) Seq(fp_path) else Nil)
    }
  }
}

// IEEE P3109 8-bit formats (Interim Report v4.0.3): binary8p4 (altfmt = 0) and
// binary8p3 (altfmt = 1). Extended domain: 0x7F/0xFF are +-Inf. Finite: they
// are the largest finite values, and a result that would overflow to Inf is NaN.
sealed trait P3109Domain
object P3109Domain {
  case object Extended extends P3109Domain
  case object Finite extends P3109Domain
}

case class P3109Formats(
  p4: P3109Domain = P3109Domain.Extended,
  p3: P3109Domain = P3109Domain.Extended,
  block: Boolean = false // Scaled mode in FPConv and the FMA (vtype bit 11)
) {
  def p4Finite = p4 == P3109Domain.Finite
  def p3Finite = p3 == P3109Domain.Finite
}

case class VectorParams(
  // In-order dispatch Queue
  vdqEntries: Int = 4,

  // Load store instruction queues (in VLSU)
  vliqEntries: Int = 4,
  vsiqEntries: Int = 4,

  // Load store in-flight queues (in VLSU)
  vlifqEntries: Int = 8,
  vsifqEntries: Int = 16,
  vlrobEntries: Int = 2,

  // Scatter-gather engine params
  vsgPorts: Int = 8,
  vsgifqEntries: Int = 4,
  vsgBuffers: Int = 3,

  // Load/store/execute/permute/maskindex issue queues
  vlissqEntries: Int = 0,
  vsissqEntries: Int = 0,
  vxissqEntries: Int = 0,
  vpissqEntries: Int = 0,

  dLen: Int = 64,
  mLen: Int = 64,
  vatSz: Int = 3,

  useSegmentedIMul: Boolean = false,
  useVectorFP: Boolean = true,          // false builds an integer-only (Zve*x) vector unit
  useScalarFPFMA: Boolean = true,       // Use shared scalar FPU all non-FMA FP instructions
  useIterativeIMul: Boolean = false,
  useElementwiseFP64: Boolean = false,
  useSegmentedFPFMA: Boolean = true,
  fmaPipeDepth: Int = 4,
  imaPipeDepth: Int = 4,

  // Minifloat support
  useMxFPFMA: Boolean = false,
  useMxConversion: Boolean = false,
  p3109: Option[P3109Formats] = None, // IEEE P3109 in place of OCP FP8 (FPConv, FMA and OPU)
  useMxOPU: Boolean = false,
  opuFP4: Boolean = false, // P3109 Binary4p2sf in the OPU, as element-format code 6 (VType.fmt_hi)
  // Scaled mode: scale registers each operand position's scale buffer holds
  scaleBufRegs: Int = 1,

  // for comparisons only
  hazardingMultiplier: Int = 0,
  hwachaLimiter: Option[Int] = None,
  enableChaining: Boolean = true,
  pipelinedVatClear: Boolean = false,
  latencyInject: Boolean = false,
  enableDAE: Boolean = true,
  enableOOO: Boolean = true,
  enableScalarVectorAddrDisambiguation: Boolean = true,

  doubleBufferSegments: Boolean = false,
  bufferStdata: Boolean = false, // adds a buffer between the backend and store segmenter

  vrfBanking: Int = 2,
  vrfHiccupBuffer: Boolean = true,

  issStructure: VectorIssueStructure = VectorIssueStructure.Unified,

  tlBuffer: BufferParams = BufferParams.default,

  // Add OPU to design
  useOpu : Boolean = false,
) {
  def opuInsns = Seq(
    saturn.insns.OPMACC.VV,
    saturn.insns.OPFMACC.VV,
    saturn.insns.OPFMACCS.VV,
    saturn.insns.OPMVIN.VX,
    saturn.insns.OPMVINBCAST.VX,
    saturn.insns.OPMVOUT.VX)
  // OPFVV/OPFVF is the encoding space a Zve*x unit must not accept. Dropping the FP functional
  // units removes most of it, but some FP-encoded instructions are hosted in integer ones.
  def supported_ex_insns = {
    val insns = issStructure.generate(this).map(_.insns).flatten ++ (if (useOpu) opuInsns else Nil)
    if (useVectorFP) insns else insns.filterNot { i =>
      i.props.contains(F3(VectorConsts.OPFVV)) || i.props.contains(F3(VectorConsts.OPFVF))
    }
  }

  // A P3109 build uses the zvfofp8min encodings for its own 8-bit formats
  def vExts = 
    (if (useMxConversion) Seq("zvfofp8min", "zfbfmin", "zvfbfmin", "zvfbfa") else Seq()) ++
    (if (useMxFPFMA) Seq() else Seq())
    .foldLeft(Seq()) { (acc, e) =>
      if (!acc.contains(e)) acc :+ e else acc
    }

  require(dLen >= 64, "dLen must be >= 64")
  require((dLen & (dLen - 1)) == 0, "dLen must be power of 2")
  require(mLen >= 64 && mLen <= 512, "mLen must be >= 64 and <= 512")
  require((mLen & (mLen - 1)) == 0, "mLen must be power of 2")
  require(p3109.isEmpty || useMxConversion, "P3109 needs useMxConversion")
  require(!opuFP4 || (useMxOPU && p3109.isDefined), "opuFP4 needs useMxOPU and P3109")
  // of the FMA pipes with 8-bit operands, only the segmented one reads P3109;
  // the tandem one would read them as OCP FP8
  require(p3109.isEmpty || !useMxFPFMA || useSegmentedFPFMA, "P3109 needs the segmented vector FMA")
  require(!scaledMode || useMxFPFMA, "scaled mode needs the 8-bit FMA")
  require(!scaledMode || useSegmentedFPFMA, "scaled mode needs the segmented FMA")

  // Scaled mode (P3109Formats.block): vtype bit 11 marks an instruction as
  // scaled and bits 14:12 hold log2 of its elements per scale byte, so vtype needs six bits
  // above altfmt (bits 10:9 being the element-format code's upper bits, used
  // by opuFP4).
  def scaledMode = p3109.exists(_.block)
  require(scaleBufRegs >= 1 && (scaleBufRegs & (scaleBufRegs - 1)) == 0, "scaleBufRegs must be a power of two")
  def vtypeFmtBits = if (scaledMode) 6 else if (opuFP4) 2 else 0
}

case object VectorParamsKey extends Field[VectorParams]

trait HasVectorParams extends HasVectorConsts { this: HasCoreParameters =>
  implicit val p: Parameters
  def vParams: VectorParams = p(VectorParamsKey)

  def dLen = vParams.dLen
  def dLenB = dLen / 8
  def dLenOffBits = log2Ceil(dLenB)

  def mLen = vParams.mLen
  def mLenB = mLen / 8
  def mLenOffBits = log2Ceil(mLenB)

  def useOpu = vParams.useOpu
  def useMxOPU = vParams.useMxOPU

  def opuParams = OPUParameters()

  def dmemTagBits = log2Ceil(vParams.vlifqEntries.max(vParams.vsifqEntries))
  def sgmemTagBits = log2Ceil(vParams.vsgifqEntries)
  def egsPerVReg = vLen / dLen
  // Scaled mode: the first scale register of a block operand whose data group
  // starts at r, LMUL 2^lmul: the group after the data, r + 2^lmul
  def scaleRegOf(r: UInt, lmul: UInt): UInt = (r +& (1.U << lmul))(4, 0)
  // LMUL of a block operand (8-bit, so EMUL = LMUL), as log2; fractional is 1
  def scaleLmul(vtype: VType): UInt =
    Mux(vtype.vlmul_sign, 0.U, vtype.vlmul_mag)
  def egsTotal = (vLen / dLen) * 32
  def vrfBankBits = log2Ceil(vParams.vrfBanking)
  def lsiqIdBits = log2Ceil(vParams.vliqEntries.max(vParams.vsiqEntries))
  val debugIdSz = 16
  def nRelease = vParams.issStructure.generate(vParams).map(_.seqs.size).reduce(_+_) + 2 + (if (useOpu) 1 else 0) // load/stores/opu

  def getEgId(vreg: UInt, eidx: UInt, eew: UInt, bitwise: Bool): UInt = {
    val base = vreg << log2Ceil(egsPerVReg)
    val off = eidx >> Mux(bitwise, log2Ceil(dLen).U, (log2Ceil(dLenB).U - eew))
    base +& off
  }
  def getByteId(vreg: UInt, eidx: UInt, eew: UInt): UInt = {
    Cat(getEgId(vreg, eidx, eew, false.B), (eidx << eew)(log2Ceil(dLenB)-1,0))
  }

  def eewByteMask(eew: UInt, validEews: Seq[Int] = Seq(0, 1, 2, 3)) = validEews.map { e =>
    Mux(e.U === eew, ((1 << (1 << e)) - 1).U, 0.U)
  }.reduce(_|_)((eLen/8)-1,0)
  def eewBitMask(eew: UInt, validEews: Seq[Int] = Seq(0, 1, 2, 3)) = FillInterleaved(8, eewByteMask(eew, validEews))


  def cqOlder(i0: UInt, i1: UInt, tail: UInt) = (i0 < i1) ^ (i0 < tail) ^ (i1 < tail)
  def dLenSplat(in: UInt, eew: UInt) = {
    val v = Wire(UInt(64.W))
    v := in
    Mux1H(UIntToOH(eew), (0 until 4).map { i => Fill(dLenB >> i, v((8<<i)-1,0)) })
  }

  def sextElem(in: UInt, in_eew: UInt): UInt = VecInit.tabulate(4)( { eew =>
    Cat(in((8 << eew)-1), in((8 << eew)-1,0)).asSInt
  })(in_eew)(64,0)

  def zextElem(in: UInt, in_eew: UInt): UInt = VecInit.tabulate(4)( { eew =>
    in((8 << eew)-1,0).pad(64)
  })(in_eew)

  def extractElem(in: UInt, in_eew: UInt, eidx: UInt): UInt = {
    val bytes = in.asTypeOf(Vec(dLenB, UInt(8.W)))
    VecInit.tabulate(4) { eew =>
      val elem = if (dLen == 64 && eew == 3) {
        in
      } else {
        VecInit(bytes.grouped(1 << eew).map(g => VecInit(g).asUInt).toSeq)(eidx(log2Ceil(dLenB)-1-eew,0))
      }
      elem((8 << eew)-1,0)
    }(in_eew)
  }

  def maxPosUInt(sew: Int) = Cat(0.U, ~(0.U(((8 << sew)-1).W)))
  def minNegUInt(sew: Int) = Cat(1.U,   0.U(((8 << sew)-1).W))
  // BigInt, not Int: Scala's Int is 32 bits and << masks the shift distance to 5 bits,
  // so at sew=3 the distance 63 becomes 31 and both bounds come out 32-bit. The UInt
  // pair above avoids this by building widths in Chisel rather than shifting in Scala.
  def maxPosSInt(sew: Int) = ((BigInt(1) << ((8 << sew)-1))-1).S
  def minNegSInt(sew: Int) = (-(BigInt(1) << ((8 << sew)-1))).S
  def maxPosFPUInt(sew: Int) = {
    val expBits = Seq(4, 5, 8, 11)(sew)
    val fracBits = (8 << sew) - expBits - 1
    Cat(0.U, ~(0.U(expBits.W)), 0.U(fracBits.W))
  }
  def minNegFPUInt(sew: Int) = {
    val expBits = Seq(4, 5, 8, 11)(sew)
    val fracBits = (8 << sew) - expBits - 1
    Cat(1.U, ~(0.U(expBits.W)), 0.U(fracBits.W))
  }
  def get_arch_mask(reg: UInt, emul: UInt) = VecInit.tabulate(4)({ lmul =>
    FillInterleaved(1 << lmul, UIntToOH(reg >> lmul)((32>>lmul)-1,0))
  })(emul)
  def log2_up(f: UInt, max: Int) = VecInit.tabulate(max)({nf => log2Ceil(nf+1).U})(f)

  def hazardMultiply(mask: UInt): UInt = if (vParams.hazardingMultiplier == 0) { mask } else {
    require((1 << vParams.hazardingMultiplier) <= egsTotal)
    VecInit(mask.asBools.grouped(1 << vParams.hazardingMultiplier).map { g =>
      Fill(1 << vParams.hazardingMultiplier, g.orR)
    }.toSeq).asUInt
  }

  def get_vm_mask(mask_resp: UInt, eidx: UInt, eew: UInt, len: Int) = {
    val lenOffBits = log2Ceil(len / 8)
    val vm_off  = ((1 << lenOffBits) - 1).U(log2Ceil(dLen).W)
    val vm_eidx = (eidx & ~(vm_off >> eew))(log2Ceil(dLen)-1,0)
    val vm_resp = (mask_resp >> vm_eidx)((len / 8)-1,0)
    Mux1H(UIntToOH(eew), (0 until 4).map { w => FillInterleaved(1 << w, vm_resp) })
  }

  def min(a: UInt, b: UInt) = Mux(a > b, b, a)
  def get_max_offset(offset: UInt, eew: UInt): UInt = min(offset, maxVLMax.U >> eew)(log2Ceil(maxVLMax),0)
}
