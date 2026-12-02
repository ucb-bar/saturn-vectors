package chipyard

import org.chipsalliance.cde.config.{Config}
import saturn.common.{VectorParams}

// ------------------------------------------------------------------------
// RISC-V VME subset (Xsfmm v0.6.6 encodings) performance targets:
// half-width datapaths with the int8 (+ OCP FP8 for Mx) outer-product unit.
// Tile edge TE = VLEN/8 (Xsfmm16t / Xsfmm32t / Xsfmm64t).

// The vector unit for VME: the OPU readout sequencer has an issue queue of its
// own (so sf.vtmv.v.t and sf.mm don't wait behind each other in program order),
// and loads and stores leave the vector unit on separate TileLink links
object VMEVectorParams {
  def opu = VectorParams.opuParams.copy(tlSplitPorts = true, opuReadoutIssqEntries = 8)
  def opuMx = VectorParams.opuMxParams.copy(tlSplitPorts = true, opuReadoutIssqEntries = 8)
  // ... with the store link on the tile's own second master port, all the way to
  // the system bus (for an L2 with several banks; see the StPort4BankRIQ configs)
  def opuStorePort = opu.copy(tlStoreTilePort = true)
  // deeper store/dispatch queues: a readout slot's stores wait in the VMU store
  // queue for their sf.vtmv.v.t rows, and dispatch is in order, so a full store
  // queue holds back the next sf.mm
  def opuDeepQ = opu.copy(vsiqEntries = 16, vdqEntries = 8, vatSz = 4)
}

// One Shuttle core with a VLEN/DLEN vector unit; system bus and tile port DLEN wide
class WithVMEShuttle(vLen: Int, dLen: Int, params: VectorParams) extends Config(
  new saturn.shuttle.WithShuttleVectorUnit(vLen, dLen, params) ++
  new chipyard.config.WithSystemBusWidth(dLen) ++
  new shuttle.common.WithShuttleTileBeatBytes(dLen / 8) ++
  new shuttle.common.WithNShuttleCores(1) ++
  new chipyard.config.AbstractConfig)

// The default VME configs: a 256 KB TCM at 0x70000000 for the operands (e.g.
// vme-fused-gemm-transpose-dbuf built with -DVME_TCM_BASE=0x70000000), so their
// loads stay inside the tile while C's stores go out to the L2
class WithVMETCM extends shuttle.common.WithTCM(size = 256L << 10)

class VMEV128D64ShuttleConfig  extends Config(new WithVMETCM ++ new WithVMEShuttle(128, 64, VMEVectorParams.opu))
class VMEV256D128ShuttleConfig extends Config(new WithVMETCM ++ new WithVMEShuttle(256, 128, VMEVectorParams.opu))
class VMEV256D64ShuttleConfig  extends Config(new WithVMETCM ++ new WithVMEShuttle(256, 64, VMEVectorParams.opu))
class VMEV512D256ShuttleConfig extends Config(new WithVMETCM ++ new WithVMEShuttle(512, 256, VMEVectorParams.opu))
class VMEV512D128ShuttleConfig extends Config(new WithVMETCM ++ new WithVMEShuttle(512, 128, VMEVectorParams.opu))
class VMEV1024D256ShuttleConfig extends Config(new WithVMETCM ++ new WithVMEShuttle(1024, 256, VMEVectorParams.opu))

class VMEV128D64MxShuttleConfig  extends Config(new WithVMETCM ++ new WithVMEShuttle(128, 64, VMEVectorParams.opuMx))
class VMEV256D128MxShuttleConfig extends Config(new WithVMETCM ++ new WithVMEShuttle(256, 128, VMEVectorParams.opuMx))
class VMEV256D64MxShuttleConfig  extends Config(new WithVMETCM ++ new WithVMEShuttle(256, 64, VMEVectorParams.opuMx))
class VMEV512D256MxShuttleConfig extends Config(new WithVMETCM ++ new WithVMEShuttle(512, 256, VMEVectorParams.opuMx))
class VMEV512D128MxShuttleConfig extends Config(new WithVMETCM ++ new WithVMEShuttle(512, 128, VMEVectorParams.opuMx))
class VMEV1024D256MxShuttleConfig extends Config(new WithVMETCM ++ new WithVMEShuttle(1024, 256, VMEVectorParams.opuMx))

// The default configs with Shuttle issuing a vector instruction from lane 1 when
// lane 0 holds a plain integer op (not only from lane 0), for kernels whose
// k-step is short enough that the core's vector issue rate sets the pace
class WithVMEVecLane1 extends shuttle.common.WithShuttleVectorIssueLane1

class VMEV128D64Lane1ShuttleConfig  extends Config(new WithVMEVecLane1 ++ new VMEV128D64ShuttleConfig)
class VMEV256D128Lane1ShuttleConfig extends Config(new WithVMEVecLane1 ++ new VMEV256D128ShuttleConfig)
class VMEV256D64Lane1ShuttleConfig  extends Config(new WithVMEVecLane1 ++ new VMEV256D64ShuttleConfig)

// ... and two vconfig-setting instructions (e.g. a readout slot's sf.msetmtypei +
// sf.msettn) issuing in the same cycle
class WithVMEVConfigPairs extends shuttle.common.WithShuttleVConfigPairs

class VMEV128D64Lane1PairShuttleConfig  extends Config(new WithVMEVConfigPairs ++ new VMEV128D64Lane1ShuttleConfig)
class VMEV256D128Lane1PairShuttleConfig extends Config(new WithVMEVConfigPairs ++ new VMEV256D128Lane1ShuttleConfig)
class VMEV256D64Lane1PairShuttleConfig  extends Config(new WithVMEVConfigPairs ++ new VMEV256D64Lane1ShuttleConfig)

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
