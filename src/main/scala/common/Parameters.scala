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

  // OPU kernels stream a tile's operand rows as many short (LMUL=1) loads: a
  // tk=4 k-step loads 12 rows, so the load queues hold a whole k-step ahead
  def opuParams = genParams.copy(
    vliqEntries = 16,
    vlissqEntries = 12,
    useOpu = true,
    useOpuColReadout = true
  )

  def opuMxParams = mxParams.copy(
    vliqEntries = 16,
    vlissqEntries = 12,
    useMxOPU = true,
    useOpu = true,
    useOpuColReadout = true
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
  def fpFMA(pipeDepth: Int, elementwiseFP64: Boolean, segmentedFPFMA: Boolean, useMxFPFMA: Boolean) = Seq(
    SIMDFPFMAFactory(pipeDepth, elementwiseFP64, segmentedFPFMA, useMxFPFMA)
  )
  def fpMisc(useMxConversion: Boolean) = Seq(
    FPDivSqrtFactory,
    FPCmpFactory,
    FPConvFactory(useMxConversion)
  )

  def allFPFUs(fmaPipeDepth: Int, useScalarFPFMA: Boolean, elementwiseFP64: Boolean, segmentedFPFMA: Boolean, useMxFPFMA: Boolean, useMxConversion: Boolean, vectorFP: Boolean = true) = {
    require(!(useScalarFPFMA && useMxFPFMA))
    if (!vectorFP) Seq() else (
      (if (useScalarFPFMA) sharedFPFMA(fmaPipeDepth) else fpFMA(fmaPipeDepth, elementwiseFP64, segmentedFPFMA, useMxFPFMA)) ++
      fpMisc(useMxConversion)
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
            allFPFUs(params.fmaPipeDepth, params.useScalarFPFMA, params.useElementwiseFP64, params.useSegmentedFPFMA, params.useMxFPFMA, params.useMxConversion, params.useVectorFP)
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
            allFPFUs(params.fmaPipeDepth, params.useScalarFPFMA, params.useElementwiseFP64, params.useSegmentedFPFMA, params.useMxFPFMA, params.useMxConversion, params.useVectorFP) ++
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
            allFPFUs(params.fmaPipeDepth, params.useScalarFPFMA, params.useElementwiseFP64, params.useSegmentedFPFMA, params.useMxFPFMA, params.useMxConversion, params.useVectorFP) ++
            (if (params.useIterativeIMul) Nil else integerMAC(params.imaPipeDepth, params.useSegmentedIMul))
          )
        )
      )
      Seq(int_path, fp_path)
    }
  }

  // Split, with the integer multiply(-accumulate) unit on the integer path
  // instead of the FP path, so integer vmul/vmacc don't take FP issue slots
  // (e.g. in a dequantizing GEMM epilogue, where FP ops dominate). The integer
  // path stays first: the OPU sequencers issue from it.
  case object SplitIntMAC extends VectorIssueStructure {
    def generate(params: VectorParams) = {
      val int_path = VXIssuePathParams(
        name = "int",
        depth = params.vxissqEntries,
        seqs = Seq(
          VXSequencerParams("int", integerFUs(params.useIterativeIMul) ++
            (if (params.useIterativeIMul) Nil else integerMAC(params.imaPipeDepth, params.useSegmentedIMul)))
        )
      )
      val fp_path = VXIssuePathParams(
        name = "fp",
        depth = params.vxissqEntries,
        seqs = Seq(
          VXSequencerParams("fp",
            allFPFUs(params.fmaPipeDepth, params.useScalarFPFMA, params.useElementwiseFP64, params.useSegmentedFPFMA, params.useMxFPFMA, params.useMxConversion))
        )
      )
      Seq(int_path, fp_path)
    }
  }

  // MultiFMA, with the integer multiply(-accumulate) unit on the integer path
  // (see SplitIntMAC)
  case object MultiFMAIntMAC extends VectorIssueStructure {
    def generate(params: VectorParams) = {
      require(!params.useScalarFPFMA)
      val int_path = VXIssuePathParams(
        name = "int",
        depth = params.vxissqEntries,
        seqs = Seq(
          VXSequencerParams("int", integerFUs(params.useIterativeIMul) ++
            (if (params.useIterativeIMul) Nil else integerMAC(params.imaPipeDepth, params.useSegmentedIMul)))
        )
      )
      val fp_path = VXIssuePathParams(
        name = "fp",
        depth = params.vxissqEntries,
        seqs = Seq(
          VXSequencerParams("fp0",
            allFPFUs(params.fmaPipeDepth, params.useScalarFPFMA, params.useElementwiseFP64, params.useSegmentedFPFMA, params.useMxFPFMA, params.useMxConversion)),
          VXSequencerParams("fp1", fpFMA(params.fmaPipeDepth, params.useElementwiseFP64, params.useSegmentedFPFMA, params.useMxFPFMA))
        )
      )
      Seq(int_path, fp_path)
    }
  }

  // MultiALU (a second integer ALU sequencer, integer multiply on the first)
  // with MultiFMA's second FP sequencer (FMA only)
  case object MultiALUFMA extends VectorIssueStructure {
    def generate(params: VectorParams) = {
      require(!params.useIterativeIMul && params.useSegmentedIMul && !params.useScalarFPFMA)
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
          VXSequencerParams("fp0",
            allFPFUs(params.fmaPipeDepth, params.useScalarFPFMA, params.useElementwiseFP64, params.useSegmentedFPFMA, params.useMxFPFMA, params.useMxConversion)),
          VXSequencerParams("fp1", fpFMA(params.fmaPipeDepth, params.useElementwiseFP64, params.useSegmentedFPFMA, params.useMxFPFMA))
        )
      )
      Seq(int_path, fp_path)
    }
  }

  // MultiALUFMA with a second FP sequencer that also converts and compares (no
  // div/sqrt), so both FP sequencers can take vfcvt/vfncvt: a requantizing
  // GEMM epilogue's convert-multiply-convert splits across them instead of
  // queueing its conversions on fp0
  case object MultiALUFP2 extends VectorIssueStructure {
    def generate(params: VectorParams) = {
      require(!params.useIterativeIMul && params.useSegmentedIMul && !params.useScalarFPFMA)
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
          VXSequencerParams("fp0",
            allFPFUs(params.fmaPipeDepth, params.useScalarFPFMA, params.useElementwiseFP64, params.useSegmentedFPFMA, params.useMxFPFMA, params.useMxConversion)),
          VXSequencerParams("fp1", fpFMA(params.fmaPipeDepth, params.useElementwiseFP64, params.useSegmentedFPFMA, params.useMxFPFMA) ++
            Seq(FPCmpFactory, FPConvFactory(params.useMxConversion)))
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
            allFPFUs(params.fmaPipeDepth, params.useScalarFPFMA, params.useElementwiseFP64, params.useSegmentedFPFMA, params.useMxFPFMA, params.useMxConversion, params.useVectorFP) ++
            (if (params.useIterativeIMul) Nil else integerMAC(params.imaPipeDepth, params.useSegmentedIMul))
          ),
          VXSequencerParams("fp1", fpFMA(params.fmaPipeDepth, params.useElementwiseFP64, params.useSegmentedFPFMA, params.useMxFPFMA))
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
          VXSequencerParams("fp", allFPFUs(params.fmaPipeDepth, params.useScalarFPFMA, params.useElementwiseFP64, params.useSegmentedFPFMA, params.useMxFPFMA, params.useMxConversion, params.useVectorFP))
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
          VXSequencerParams("fp", allFPFUs(params.fmaPipeDepth, params.useScalarFPFMA, params.useElementwiseFP64, params.useSegmentedFPFMA, params.useMxFPFMA, params.useMxConversion, params.useVectorFP))
        )
      )
      // Unlike Unified/Shared/Split, integerMAC does not share this sequencer, so without the FP
      // units it would be empty and fail elaboration.
      Seq(int_path) ++ (if (params.useVectorFP) Seq(fp_path) else Nil)
    }
  }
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
  // OPU readouts (sf.vtmv.v.t): > 0 gives their sequencer an issue queue of its
  // own, so readouts and sf.mm no longer wait behind each other in program order;
  // 0 keeps them in the int issue queue
  opuReadoutIssqEntries: Int = 0,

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
  useMxOPU: Boolean = false,

  // VME instructions that read out columns (sf.vtmv.v.t, TSS pattern = column):
  // the OPU's horizontal pipe (in_pipe_h/out_pipe_h) that this needs
  useOpuColReadout: Boolean = false,

  // vtscale (non-standard) and OCP MXFP8 block scaling in the OPU: per-tile
  // e8m0 row (A) and column (B) scales applied to every FP8 opacc, rounded
  // once per k-step into FP32. Needs useMxOPU.
  useOpuScale: Boolean = false,

  // vtadd mtd, mts (non-standard): mtd += mts scaled by mtd's vtscale row and
  // column scales, rounded once into FP32, through the cells' FP8 FMA. Lets a
  // kernel accumulate a block unscaled in scratch tiles, then fold it into
  // result tiles scaled. Needs useOpuScale.
  useOpuTileAdd: Boolean = false,
  // vtadd's FP32 row scales (vtscale under vtype e32), the multiplier f in
  // mtd += mts * f * 2^rs * 2^cs. Off, vtadd scales by the e8m0 row and column
  // scales alone (block scales that are powers of two, e.g. DeepSeek's UE8M0):
  // each cell's FMA then adds mts's entry in place of its product, so its
  // multiplier stays the FP8 4 x 4 bits instead of a full FP32 24 x 24.
  opuTileAddF32Scale: Boolean = true,
  // With opuTileAddF32Scale off: vtadd keeps a row scale f, of FP8 precision.
  // vtscale under vtype e32 still loads FP32 values, rounded (RNE) to 4
  // significant bits as they're written -- any E4M3 or E5M2 value exactly, with
  // FP32's exponent range -- so each cell's multiplier is 24 x 4 bits (the
  // source entry times f) instead of 24 x 24.
  opuTileAddFP8Scale: Boolean = false,

  // OPU array pipelining: N register stages cut each side of the cluster array
  // into N+1 sections, broadcast within a section and a cycle apart between
  // adjacent ones. 0 is the broadcast array; dLen/32 - 1 puts a stage between
  // every two clusters.
  opuNSystolic: Int = 0,
  // OPU cell zero gating: each cell's int8 and FP8 datapaths see their
  // operands, and the accumulator, only while doing a MAC of their kind
  opuZeroGating: Boolean = false,
  // OPU hierarchy: build the array of one OuterProductSection per systolic
  // section (each holding its clusters and the stage registers into the next)
  // instead of a flat array of clusters. Same timing; needs opuNSystolic > 0
  // and sections of equal size.
  opuSectionHier: Boolean = false,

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
  // Loads and stores leave the vector unit on separate TileLink edges rather than
  // merged by a crossbar onto one, so the tile can serve them in the same cycle
  // when they go to different places (e.g. operand loads from the TCM while the
  // stores go out to the L2)
  tlSplitPorts: Boolean = false,
  // With tlSplitPorts on Shuttle: the store edge leaves the tile on its own master
  // port (the vector unit's tlNode) rather than sharing the tile crossbar's, so
  // loads and stores stay on separate links to the system bus (and, with a banked
  // L2, mostly to separate banks). Stores to this core's TCM then go out of the
  // tile and back in through its slave port.
  tlStoreTilePort: Boolean = false,

  // Add OPU to design
  useOpu : Boolean = false,
) {
  // Xsfmm v0.6.6 subset implemented by the outer-product unit (RISC-V VME stand-in)
  def opuInsns = Seq(
    saturn.insns.SF_MM_INT,
    saturn.insns.SF_MM_FP8,
    saturn.insns.SF_VTMV_V_T,
    saturn.insns.SF_VTMV_T_V,
    saturn.insns.SF_VTZERO_T,
    saturn.insns.SF_VTDISCARD) ++
    (if (useOpuScale) Seq(saturn.insns.SF_VTSCALE) else Nil) ++ // MXFP8 block scales (FP8 path only)
    (if (useOpuTileAdd) Seq(saturn.insns.SF_VTADD) else Nil) ++
    (if (useOpuTileAdd && (opuTileAddF32Scale || opuTileAddFP8Scale)) Seq(saturn.insns.SF_VTSCALE_F32) else Nil)
  // Matrix configurations accepted by vsetvl when vtwiden != 0: (SEW, TWIDEN)
  def opuMatrixTypes: Seq[(Int, Int)] = if (useOpu) Seq((8, 4), (32, 1)) else Nil
  // Tile edge for TEW=32 tiles: one tile row of 8-bit operands fills a vector register
  def opuTE(vLen: Int): Int = if (useOpu) vLen / 8 else 0
  // OPFVV/OPFVF is the encoding space a Zve*x unit must not accept. Dropping the FP functional
  // units removes most of it, but some FP-encoded instructions are hosted in integer ones.
  def supported_ex_insns = {
    val insns = issStructure.generate(this).map(_.insns).flatten
    val exInsns = if (useVectorFP) insns else insns.filterNot { i =>
      i.props.contains(F3(VectorConsts.OPFVV)) || i.props.contains(F3(VectorConsts.OPFVF))
    }
    exInsns ++ (if (useOpu) opuInsns else Nil)
  }

  def vExts: Seq[String] = (
    (if (useMxConversion) Seq("zvfofp8min", "zfbfmin", "zvfbfmin", "zvfbfa") else Seq[String]()) ++
    (if (useOpu) Seq("xsfmmbase", "xsfmm32a8i") else Seq[String]()) ++
    (if (useOpu && useMxOPU) Seq("xsfmm32a8f") else Seq[String]()) ++
    (if (useOpuScale) Seq("xvtscale") else Seq[String]()) ++
    (if (useOpuTileAdd) Seq("xvtadd") else Seq[String]())
  ).distinct

  require(dLen >= 64, "dLen must be >= 64")
  require((dLen & (dLen - 1)) == 0, "dLen must be power of 2")
  require(!tlStoreTilePort || tlSplitPorts, "tlStoreTilePort needs tlSplitPorts")
  require(!useOpuScale || (useOpu && useMxOPU), "useOpuScale needs the Mx OPU (useMxOPU)")
  require(!useOpuTileAdd || useOpuScale, "useOpuTileAdd needs useOpuScale")
  require(!(opuTileAddF32Scale && opuTileAddFP8Scale), "opuTileAddFP8Scale needs opuTileAddF32Scale off")
  require(mLen >= 64 && mLen <= 512, "mLen must be >= 64 and <= 512")
  require((mLen & (mLen - 1)) == 0, "mLen must be power of 2")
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
  def useOpuColReadout = vParams.useOpuColReadout
  def useOpuScale = vParams.useOpuScale
  def useOpuTileAdd = vParams.useOpuTileAdd
  // vtadd with FP32 row scales (VectorParams.opuTileAddF32Scale)
  def useOpuTileScaleF32 = vParams.useOpuTileAdd && vParams.opuTileAddF32Scale
  // vtadd with FP8-precision row scales (VectorParams.opuTileAddFP8Scale)
  def useOpuTileScaleFP8 = vParams.useOpuTileAdd && !vParams.opuTileAddF32Scale && vParams.opuTileAddFP8Scale
  // vtadd has a row scale f (vtscale under e32), of either precision
  def useOpuTileRowScale = useOpuTileScaleF32 || useOpuTileScaleFP8
  // A stored row scale: FP32, or FP8 precision's {sign, 8-bit exponent, 3-bit mantissa}
  def opuTileRowScaleBits = if (useOpuTileScaleF32) 32 else 12

  def opuParams = OPUParameters()
  def opuTE = vParams.opuTE(vLen)

  def dmemTagBits = log2Ceil(vParams.vlifqEntries.max(vParams.vsifqEntries))
  def sgmemTagBits = log2Ceil(vParams.vsgifqEntries)
  def egsPerVReg = vLen / dLen
  def egsTotal = (vLen / dLen) * 32
  def vrfBankBits = log2Ceil(vParams.vrfBanking)
  def lsiqIdBits = log2Ceil(vParams.vliqEntries.max(vParams.vsiqEntries))
  val debugIdSz = 16
  def nRelease = vParams.issStructure.generate(vParams).map(_.seqs.size).reduce(_+_) + 2 + (if (useOpu) 2 else 0) // load/stores/opu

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
