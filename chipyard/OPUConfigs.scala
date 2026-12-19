package chipyard

import org.chipsalliance.cde.config.{Config}
import saturn.common.{VectorParams, VectorIssueStructure}

// ------------------------------------------------------------------------
// RISC-V VME subset (Xsfmm v0.6.6 encodings) performance targets:
// half-width datapaths with the int8 (+ OCP FP8 for Mx) outer-product unit.
// Tile edge TE = VLEN/8 (Xsfmm16t / Xsfmm32t / Xsfmm64t).

// The vector unit for VME: the OPU readout sequencer has an issue queue of its
// own (so sf.vtmv.v.t and sf.mm don't wait behind each other in program order),
// and loads and stores leave the vector unit on separate TileLink links
object VMEVectorParams {
  def opuBase = VectorParams.opuParams.copy(tlSplitPorts = true, opuReadoutIssqEntries = 8)
  def opuMxBase = VectorParams.opuMxParams.copy(tlSplitPorts = true, opuReadoutIssqEntries = 8)
  // The defaults: the best measured on the XNNPACK int8 VME GEMMs and
  // vme-fused-gemm-transpose-dbuf (VMEV128D64Mx, K = 16..256), with
  // WithVMEVecLane1 and WithVMEVConfigPairs in the default configs below:
  //  - deeper dispatch, integer/FP and store issue queues: dispatch is in order,
  //    so a full issue queue -- e.g. the FP one, behind a GEMM epilogue's
  //    conversions and scales -- stops everything behind it, the next tile's
  //    loads and sf.mm included. vatSz stays 5 (32 instructions in flight);
  //  - a second FP sequencer (FMA only) beside the one that also converts and
  //    compares, and integer vmul/vmacc on the integer path (MultiFMAIntMAC):
  //    the requantizing epilogues' FP work no longer serializes on one FP
  //    sequencer. (A second integer ALU, with or without conversions on the
  //    second FP sequencer, measured no better for qs8 and within 1% for qd8.)
  private def best(p: VectorParams) = p.copy(issStructure = VectorIssueStructure.MultiFMAIntMAC,
    vsiqEntries = 16, vdqEntries = 8, vxissqEntries = 8, vsissqEntries = 8)
  def opu = best(opuBase)
  def opuMx = best(opuMxBase)
  // ... with vtscale and MXFP8 (e8m0) block-scaled FP8 opaccs
  // (and vtadd: a block accumulated unscaled, folded into result tiles scaled)
  def opuMxScale = opuMx.copy(useOpuScale = true, useOpuTileAdd = true)

  // Variants measured against the defaults (relative to the base parameters)
  // ... with the store link on the tile's own second master port, all the way to
  // the system bus (for an L2 with several banks; see the StPort4BankRIQ configs)
  def opuStorePort = opuBase.copy(tlStoreTilePort = true)
  // deeper store/dispatch queues: a readout slot's stores wait in the VMU store
  // queue for their sf.vtmv.v.t rows, and dispatch is in order, so a full store
  // queue holds back the next sf.mm
  def opuDeepQ = opuBase.copy(vsiqEntries = 16, vdqEntries = 8, vatSz = 4)
  // ... with a second FP sequencer (FMA only: vfmul/vfadd/vfmacc) beside the one
  // that also runs conversions, compares and integer vmacc -- for GEMM epilogues
  // that the single FP sequencer of the Split structure serializes
  def opuMxFMA2 = opuMxBase.copy(issStructure = VectorIssueStructure.MultiFMA)
  // ... with integer vmul/vmacc moved from the FP sequencer to the integer one
  def opuMxIMAC = opuMxBase.copy(issStructure = VectorIssueStructure.SplitIntMAC)
  // ... both: a second FP sequencer and integer vmul/vmacc on the integer path
  def opuMxFMA2IMAC = opuMxBase.copy(issStructure = VectorIssueStructure.MultiFMAIntMAC)
  // ... a second integer ALU sequencer (integer multiply off the FP path, on the first)
  def opuMxMALU = opuMxBase.copy(issStructure = VectorIssueStructure.MultiALU)
  // ... both second sequencers: integer ALU and FP FMA
  def opuMxMALUFMA2 = opuMxBase.copy(issStructure = VectorIssueStructure.MultiALUFMA)
  // the defaults' queues with the base issue structure (Split)
  def opuMxDeepQ = opuMxBase.copy(vsiqEntries = 16, vdqEntries = 8, vxissqEntries = 8, vsissqEntries = 8)
  def opuMxFMA2IMACDeepQ = opuMxDeepQ.copy(issStructure = VectorIssueStructure.MultiFMAIntMAC)
  // ... a second integer ALU sequencer and a second FP sequencer that also
  // converts (MultiALUFP2), and the same with that FP sequencer FMA-only
  // (MultiALUFMA), to tell the two apart
  def opuMxMALUFP2DeepQ = opuMxDeepQ.copy(issStructure = VectorIssueStructure.MultiALUFP2)
  def opuMxMALUFMA2DeepQ = opuMxDeepQ.copy(issStructure = VectorIssueStructure.MultiALUFMA)
}

// One Shuttle core with a VLEN/DLEN vector unit; system bus and tile port DLEN wide
class WithVMEShuttle(vLen: Int, dLen: Int, params: VectorParams) extends Config(
  new saturn.shuttle.WithShuttleVectorUnit(vLen, dLen, params) ++
  new chipyard.config.WithSystemBusWidth(dLen) ++
  new shuttle.common.WithShuttleTileBeatBytes(dLen / 8) ++
  new shuttle.common.WithNShuttleCores(1) ++
  new chipyard.config.AbstractConfig)

// The default VME configs: a 256 KB TCM at 0x70000000 for the operands (e.g.
// vme-fused-gemm-transpose-dbuf built with -DVME_TCM_BASE=0x70000000, or
// XNNPACK's packed activations with -DXNN_VME_PACK_BASE=0x70000000), so their
// loads stay inside the tile while C's stores go out to the L2
class WithVMETCM extends shuttle.common.WithTCM(size = 256L << 10)
// ... with Shuttle's lane-1 vector issue and paired vconfig instructions (below)
class WithVMETile extends Config(new WithVMEVConfigPairs ++ new WithVMEVecLane1 ++ new WithVMETCM)

class VMEV128D64ShuttleConfig  extends Config(new WithVMETile ++ new WithVMEShuttle(128, 64, VMEVectorParams.opu))
class VMEV256D128ShuttleConfig extends Config(new WithVMETile ++ new WithVMEShuttle(256, 128, VMEVectorParams.opu))
class VMEV256D64ShuttleConfig  extends Config(new WithVMETile ++ new WithVMEShuttle(256, 64, VMEVectorParams.opu))
class VMEV512D256ShuttleConfig extends Config(new WithVMETile ++ new WithVMEShuttle(512, 256, VMEVectorParams.opu))
class VMEV512D128ShuttleConfig extends Config(new WithVMETile ++ new WithVMEShuttle(512, 128, VMEVectorParams.opu))
class VMEV1024D256ShuttleConfig extends Config(new WithVMETile ++ new WithVMEShuttle(1024, 256, VMEVectorParams.opu))

class VMEV128D64MxShuttleConfig  extends Config(new WithVMETile ++ new WithVMEShuttle(128, 64, VMEVectorParams.opuMx))
// ... with vtscale (MXFP8 block scaling; spike: --isa=..._xvtscale)
class VMEV128D64MxScaleShuttleConfig extends Config(new WithVMETile ++ new WithVMEShuttle(128, 64, VMEVectorParams.opuMxScale))
class VMEV256D128MxScaleShuttleConfig extends Config(new WithVMETile ++ new WithVMEShuttle(256, 128, VMEVectorParams.opuMxScale))
class VMEV512D256MxScaleShuttleConfig extends Config(new WithVMETile ++ new WithVMEShuttle(512, 256, VMEVectorParams.opuMxScale))
// ... quarter width (R = VLEN/DLEN = 4)
class VMEV256D64MxScaleShuttleConfig  extends Config(new WithVMETile ++ new WithVMEShuttle(256, 64, VMEVectorParams.opuMxScale))
class VMEV512D128MxScaleShuttleConfig extends Config(new WithVMETile ++ new WithVMEShuttle(512, 128, VMEVectorParams.opuMxScale))
// ... V512D256 with 4x the L2 (2 MB) and the TCM (1 MB): at M = N = 256, K = 512
// a GEMM's A, B and C (512 KB) no longer fit the default 512 KB L2
class VMEV512D256MxScaleBigMemShuttleConfig extends Config(
  new freechips.rocketchip.subsystem.WithInclusiveCache(capacityKB = 2048) ++
  new shuttle.common.WithTCM(size = 1L << 20) ++
  new WithVMETile ++ new WithVMEShuttle(512, 256, VMEVectorParams.opuMxScale))
// ... checked instruction by instruction against spike (testchipip cospike; run
// with a spike that has Zvt, e.g. built against it via RISCV=<spike-zvt install>)
class VMEV128D64MxCosimShuttleConfig extends Config(
  new chipyard.harness.WithCospike ++
  new chipyard.config.WithTraceIO ++
  new shuttle.common.WithShuttleDebugROB ++
  new VMEV128D64MxShuttleConfig)
// ... with a TACIT (timing-accurate control-flow trace) encoder. Target 0 (the
// always-ready sink) never stalls the core; the arbiter monitor writes the
// encoded stream to trace_monitor_*.encoded.trace in the simulator's working
// directory, for software/tacit_decoder. (No TraceSinkDMA: its 256 B register
// block isn't page-aligned, which Saturn's PipelinedFaultCheck requires.)
class VMEV128D64MxTacitShuttleConfig extends Config(
  new tacit.WithTraceSinkAlways(0) ++
  new chipyard.config.WithTraceArbiterMonitor ++
  new chipyard.WithTacitEncoder ++
  new VMEV128D64MxShuttleConfig)
class VMEV128D64MxFMA2ShuttleConfig extends Config(new WithVMETCM ++ new WithVMEShuttle(128, 64, VMEVectorParams.opuMxFMA2))
class VMEV128D64MxIMACShuttleConfig extends Config(new WithVMETCM ++ new WithVMEShuttle(128, 64, VMEVectorParams.opuMxIMAC))
class VMEV128D64MxFMA2IMACShuttleConfig extends Config(new WithVMETCM ++ new WithVMEShuttle(128, 64, VMEVectorParams.opuMxFMA2IMAC))
class VMEV128D64MxMALUShuttleConfig extends Config(new WithVMETCM ++ new WithVMEShuttle(128, 64, VMEVectorParams.opuMxMALU))
class VMEV128D64MxMALUFMA2ShuttleConfig extends Config(new WithVMETCM ++ new WithVMEShuttle(128, 64, VMEVectorParams.opuMxMALUFMA2))
// DLEN = VLEN: twice the vector datapath, and a 16x16-cell OPU array (one opacc
// per k-step of a 16x16 tile, 256 MACs)
class VMEV128D128MxShuttleConfig extends Config(new WithVMETile ++ new WithVMEShuttle(128, 128, VMEVectorParams.opuMx))
class VMEV256D128MxShuttleConfig extends Config(new WithVMETile ++ new WithVMEShuttle(256, 128, VMEVectorParams.opuMx))
class VMEV256D64MxShuttleConfig  extends Config(new WithVMETile ++ new WithVMEShuttle(256, 64, VMEVectorParams.opuMx))
class VMEV512D256MxShuttleConfig extends Config(new WithVMETile ++ new WithVMEShuttle(512, 256, VMEVectorParams.opuMx))
class VMEV512D128MxShuttleConfig extends Config(new WithVMETile ++ new WithVMEShuttle(512, 128, VMEVectorParams.opuMx))
class VMEV1024D256MxShuttleConfig extends Config(new WithVMETile ++ new WithVMEShuttle(1024, 256, VMEVectorParams.opuMx))

// The default configs with Shuttle issuing a vector instruction from lane 1 when
// lane 0 holds a plain integer op (not only from lane 0), for kernels whose
// k-step is short enough that the core's vector issue rate sets the pace
class WithVMEVecLane1 extends shuttle.common.WithShuttleVectorIssueLane1

class VMEV128D64Lane1ShuttleConfig  extends Config(new WithVMEVecLane1 ++ new VMEV128D64SplitShuttleConfig)
class VMEV256D128Lane1ShuttleConfig extends Config(new WithVMEVecLane1 ++ new VMEV256D128SplitShuttleConfig)
class VMEV256D64Lane1ShuttleConfig  extends Config(new WithVMEVecLane1 ++ new VMEV256D64SplitShuttleConfig)

// ... and two vconfig-setting instructions (e.g. a readout slot's sf.msetmtypei +
// sf.msettn) issuing in the same cycle
class WithVMEVConfigPairs extends shuttle.common.WithShuttleVConfigPairs

class VMEV128D64Lane1PairShuttleConfig  extends Config(new WithVMEVConfigPairs ++ new VMEV128D64Lane1ShuttleConfig)
class VMEV256D128Lane1PairShuttleConfig extends Config(new WithVMEVConfigPairs ++ new VMEV256D128Lane1ShuttleConfig)
class VMEV256D64Lane1PairShuttleConfig  extends Config(new WithVMEVConfigPairs ++ new VMEV256D64Lane1ShuttleConfig)

// The configs the defaults were measured against: the base parameters (Split
// issue structure, default queues) without lane-1 issue or vconfig pairs
class VMEV128D64SplitShuttleConfig   extends Config(new WithVMETCM ++ new WithVMEShuttle(128, 64, VMEVectorParams.opuBase))
class VMEV256D128SplitShuttleConfig  extends Config(new WithVMETCM ++ new WithVMEShuttle(256, 128, VMEVectorParams.opuBase))
class VMEV256D64SplitShuttleConfig   extends Config(new WithVMETCM ++ new WithVMEShuttle(256, 64, VMEVectorParams.opuBase))
class VMEV128D64MxSplitShuttleConfig extends Config(new WithVMETCM ++ new WithVMEShuttle(128, 64, VMEVectorParams.opuMxBase))
class VMEV128D128MxSplitShuttleConfig extends Config(new WithVMETCM ++ new WithVMEShuttle(128, 128, VMEVectorParams.opuMxBase))
class VMEV256D128MxSplitShuttleConfig extends Config(new WithVMETCM ++ new WithVMEShuttle(256, 128, VMEVectorParams.opuMxBase))
class VMEV256D64MxSplitShuttleConfig  extends Config(new WithVMETCM ++ new WithVMEShuttle(256, 64, VMEVectorParams.opuMxBase))
// The Mx configs with lane-1 vector issue, paired vconfig instructions and the
// deeper queues of opuMxDeepQ (integer/FP issue queues included)
// (VMEV128D64MxFMA2IMACLane1PairDeepQShuttleConfig is the default, VMEV128D64MxShuttleConfig.)
class VMEV128D64MxLane1PairDeepQShuttleConfig extends Config(
  new WithVMEVConfigPairs ++ new WithVMEVecLane1 ++ new WithVMETCM ++ new WithVMEShuttle(128, 64, VMEVectorParams.opuMxDeepQ))
class VMEV128D64MxFMA2IMACLane1PairDeepQShuttleConfig extends Config(
  new WithVMEVConfigPairs ++ new WithVMEVecLane1 ++ new WithVMETCM ++ new WithVMEShuttle(128, 64, VMEVectorParams.opuMxFMA2IMACDeepQ))
class VMEV128D64MxMALUFP2Lane1PairDeepQShuttleConfig extends Config(
  new WithVMEVConfigPairs ++ new WithVMEVecLane1 ++ new WithVMETCM ++ new WithVMEShuttle(128, 64, VMEVectorParams.opuMxMALUFP2DeepQ))
class VMEV128D64MxMALUFMA2Lane1PairDeepQShuttleConfig extends Config(
  new WithVMEVConfigPairs ++ new WithVMEVecLane1 ++ new WithVMETCM ++ new WithVMEShuttle(128, 64, VMEVectorParams.opuMxMALUFMA2DeepQ))

class VMEV128D64Lane1PairDeepQShuttleConfig extends Config(
  new WithVMEVConfigPairs ++ new WithVMEVecLane1 ++ new WithVMETCM ++ new WithVMEShuttle(128, 64, VMEVectorParams.opuDeepQ))
class VMEV256D128Lane1PairDeepQShuttleConfig extends Config(
  new WithVMEVConfigPairs ++ new WithVMEVecLane1 ++ new WithVMETCM ++ new WithVMEShuttle(256, 128, VMEVectorParams.opuDeepQ))

// Without a TCM, operands in the L2: loads and stores on separate links all the
// way to a four-bank L2 (the store link on its own tile master port), so they
// meet only when they hit the same bank in the same cycle
class WithVMEStorePort4Bank extends freechips.rocketchip.subsystem.WithNBanks(4)

class VMEV128D64StPort4BankRIQShuttleConfig  extends Config(
  new WithVMEStorePort4Bank ++ new WithVMEShuttle(128, 64, VMEVectorParams.opuStorePort))
class VMEV256D128StPort4BankRIQShuttleConfig extends Config(
  new WithVMEStorePort4Bank ++ new WithVMEShuttle(256, 128, VMEVectorParams.opuStorePort))
class VMEV256D64StPort4BankRIQShuttleConfig  extends Config(
  new WithVMEStorePort4Bank ++ new WithVMEShuttle(256, 64, VMEVectorParams.opuStorePort))
class VMEV512D256StPort4BankRIQShuttleConfig extends Config(
  new WithVMEStorePort4Bank ++ new WithVMEShuttle(512, 256, VMEVectorParams.opuStorePort))
class VMEV512D128StPort4BankRIQShuttleConfig extends Config(
  new WithVMEStorePort4Bank ++ new WithVMEShuttle(512, 128, VMEVectorParams.opuStorePort))
class VMEV1024D256StPort4BankRIQShuttleConfig extends Config(
  new WithVMEStorePort4Bank ++ new WithVMEShuttle(1024, 256, VMEVectorParams.opuStorePort))

class VMEV512D256RocketConfig extends Config(
  new saturn.rocket.WithRocketVectorUnit(512, 256, VectorParams.opuParams) ++
  new chipyard.config.WithSystemBusWidth(256) ++
  new freechips.rocketchip.rocket.WithNHugeCores(1) ++
  new chipyard.config.AbstractConfig)

class VMEV512D128RocketConfig extends Config(
  new saturn.rocket.WithRocketVectorUnit(512, 128, VectorParams.opuParams) ++
  new chipyard.config.WithSystemBusWidth(128) ++
  new freechips.rocketchip.rocket.WithNHugeCores(1) ++
  new chipyard.config.AbstractConfig)

class VMEV128D64DualShuttleConfig extends Config(
  new saturn.shuttle.WithShuttleVectorUnit(128, 64, VectorParams.opuParams) ++
  new chipyard.config.WithSystemBusWidth(64) ++
  new shuttle.common.WithTCM(size=128L << 10) ++
  new shuttle.common.WithShuttleTileBeatBytes(8) ++
  new shuttle.common.WithNShuttleCores(2) ++
  new chipyard.config.AbstractConfig)

// ------------------------------------------------------------------------
// OPU array pipelining sweeps (VectorParams.opuNSystolic): Sys<N> puts N
// register stages across each side of the cluster array, N+1 sections to a
// side, up to DLEN/32 - 1 (a stage between every two clusters). The configs
// above are the broadcast array, Sys0.
class VMEV128D64Sys1ShuttleConfig    extends Config(new WithVMETile ++ new WithVMEShuttle(128, 64, VMEVectorParams.opu.copy(opuNSystolic = 1)))
class VMEV256D128MxSys1ShuttleConfig extends Config(new WithVMETile ++ new WithVMEShuttle(256, 128, VMEVectorParams.opuMx.copy(opuNSystolic = 1)))
class VMEV256D128MxSys2ShuttleConfig extends Config(new WithVMETile ++ new WithVMEShuttle(256, 128, VMEVectorParams.opuMx.copy(opuNSystolic = 2)))
class VMEV256D128MxSys3ShuttleConfig extends Config(new WithVMETile ++ new WithVMEShuttle(256, 128, VMEVectorParams.opuMx.copy(opuNSystolic = 3)))
class VMEV512D256Sys1ShuttleConfig   extends Config(new WithVMETile ++ new WithVMEShuttle(512, 256, VMEVectorParams.opu.copy(opuNSystolic = 1)))
class VMEV512D256Sys3ShuttleConfig   extends Config(new WithVMETile ++ new WithVMEShuttle(512, 256, VMEVectorParams.opu.copy(opuNSystolic = 3)))
class VMEV512D256Sys7ShuttleConfig   extends Config(new WithVMETile ++ new WithVMEShuttle(512, 256, VMEVectorParams.opu.copy(opuNSystolic = 7)))

// With the column-readout pipe (useOpuColReadout), for testing column moves
class VMEV256D128MxColSys0ShuttleConfig extends Config(new WithVMETile ++ new WithVMEShuttle(256, 128, VMEVectorParams.opuMx.copy(useOpuColReadout = true)))
class VMEV256D128MxColSys1ShuttleConfig extends Config(new WithVMETile ++ new WithVMEShuttle(256, 128, VMEVectorParams.opuMx.copy(useOpuColReadout = true, opuNSystolic = 1)))
