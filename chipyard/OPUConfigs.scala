package chipyard

import org.chipsalliance.cde.config.{Config}
import saturn.common.{VectorParams}

// ------------------------------------------------------------------------
// RISC-V VME subset (Xsfmm v0.6.6 encodings) performance targets:
// half-width datapaths with the int8 + OCP FP8 outer-product unit.
// Tile edge TE = VLEN/8 (Xsfmm16t / Xsfmm32t / Xsfmm64t).

class VMEV128D64MxShuttleConfig extends Config(
  new saturn.shuttle.WithShuttleVectorUnit(128, 64, VectorParams.opuMxParams) ++
  new chipyard.config.WithSystemBusWidth(64) ++
  new shuttle.common.WithShuttleTileBeatBytes(8) ++
  new shuttle.common.WithNShuttleCores(1) ++
  new chipyard.config.AbstractConfig)

class VMEV256D128MxShuttleConfig extends Config(
  new saturn.shuttle.WithShuttleVectorUnit(256, 128, VectorParams.opuMxParams) ++
  new chipyard.config.WithSystemBusWidth(128) ++
  new shuttle.common.WithShuttleTileBeatBytes(16) ++
  new shuttle.common.WithNShuttleCores(1) ++
  new chipyard.config.AbstractConfig)

class VMEV256D64MxShuttleConfig extends Config(
  new saturn.shuttle.WithShuttleVectorUnit(256, 64, VectorParams.opuMxParams) ++
  new chipyard.config.WithSystemBusWidth(64) ++
  new shuttle.common.WithShuttleTileBeatBytes(8) ++
  new shuttle.common.WithNShuttleCores(1) ++
  new chipyard.config.AbstractConfig)

class VMEV512D256MxShuttleConfig extends Config(
  new saturn.shuttle.WithShuttleVectorUnit(512, 256, VectorParams.opuMxParams) ++
  new chipyard.config.WithSystemBusWidth(256) ++
  new shuttle.common.WithShuttleTileBeatBytes(32) ++
  new shuttle.common.WithNShuttleCores(1) ++
  new chipyard.config.AbstractConfig)

class VMEV512D128MxShuttleConfig extends Config(
  new saturn.shuttle.WithShuttleVectorUnit(512, 128, VectorParams.opuMxParams) ++
  new chipyard.config.WithSystemBusWidth(128) ++
  new shuttle.common.WithShuttleTileBeatBytes(16) ++
  new shuttle.common.WithNShuttleCores(1) ++
  new chipyard.config.AbstractConfig)

class VMEV1024D256MxShuttleConfig extends Config(
  new saturn.shuttle.WithShuttleVectorUnit(1024, 256, VectorParams.opuMxParams) ++
  new chipyard.config.WithSystemBusWidth(256) ++
  new shuttle.common.WithShuttleTileBeatBytes(32) ++
  new shuttle.common.WithNShuttleCores(1) ++
  new chipyard.config.AbstractConfig)

class VMEV128D64ShuttleConfig extends Config(
  new saturn.shuttle.WithShuttleVectorUnit(128, 64, VectorParams.opuParams) ++
  new chipyard.config.WithSystemBusWidth(64) ++
  new shuttle.common.WithShuttleTileBeatBytes(8) ++
  new shuttle.common.WithNShuttleCores(1) ++
  new chipyard.config.AbstractConfig)

class VMEV256D128ShuttleConfig extends Config(
  new saturn.shuttle.WithShuttleVectorUnit(256, 128, VectorParams.opuParams) ++
  new chipyard.config.WithSystemBusWidth(128) ++
  new shuttle.common.WithShuttleTileBeatBytes(16) ++
  new shuttle.common.WithNShuttleCores(1) ++
  new chipyard.config.AbstractConfig)

class VMEV256D64ShuttleConfig extends Config(
  new saturn.shuttle.WithShuttleVectorUnit(256, 64, VectorParams.opuParams) ++
  new chipyard.config.WithSystemBusWidth(64) ++
  new shuttle.common.WithShuttleTileBeatBytes(8) ++
  new shuttle.common.WithNShuttleCores(1) ++
  new chipyard.config.AbstractConfig)

class VMEV512D256ShuttleConfig extends Config(
  new saturn.shuttle.WithShuttleVectorUnit(512, 256, VectorParams.opuParams) ++
  new chipyard.config.WithSystemBusWidth(256) ++
  new shuttle.common.WithShuttleTileBeatBytes(32) ++
  new shuttle.common.WithNShuttleCores(1) ++
  new chipyard.config.AbstractConfig)

class VMEV512D128ShuttleConfig extends Config(
  new saturn.shuttle.WithShuttleVectorUnit(512, 128, VectorParams.opuParams) ++
  new chipyard.config.WithSystemBusWidth(128) ++
  new shuttle.common.WithShuttleTileBeatBytes(16) ++
  new shuttle.common.WithNShuttleCores(1) ++
  new chipyard.config.AbstractConfig)

// The VLEN=512 configs plus a 256 KB TCM at 0x70000000, enough for the fused
// GEMM benchmarks' A^T and B at K = 512 (vme-fused-gemm-transpose-dbuf built
// with -DVME_TCM_BASE=0x70000000), so its operand loads stay out of the L2.
class VMEV512D256TCMShuttleConfig extends Config(
  new shuttle.common.WithTCM(size = 256L << 10) ++
  new VMEV512D256ShuttleConfig)

class VMEV512D128TCMShuttleConfig extends Config(
  new shuttle.common.WithTCM(size = 256L << 10) ++
  new VMEV512D128ShuttleConfig)

// The same 256 KB TCM on the smaller configs (the benchmark sizes its operand
// arrays for TE = 64, so it needs all 256 KB at any VLEN)
class VMEV128D64TCMShuttleConfig extends Config(
  new shuttle.common.WithTCM(size = 256L << 10) ++
  new VMEV128D64ShuttleConfig)

class VMEV256D128TCMShuttleConfig extends Config(
  new shuttle.common.WithTCM(size = 256L << 10) ++
  new VMEV256D128ShuttleConfig)

class VMEV256D64TCMShuttleConfig extends Config(
  new shuttle.common.WithTCM(size = 256L << 10) ++
  new VMEV256D64ShuttleConfig)

// The OPU readout sequencer with an 8-entry issue queue of its own
// (opuReadoutIssqEntries), so sf.vtmv.v.t and sf.mm no longer wait behind each
// other in the int issue queue
class VMEV256D64RIQShuttleConfig extends Config(
  new saturn.shuttle.WithShuttleVectorUnit(256, 64, VectorParams.opuParams.copy(opuReadoutIssqEntries = 8)) ++
  new chipyard.config.WithSystemBusWidth(64) ++
  new shuttle.common.WithShuttleTileBeatBytes(8) ++
  new shuttle.common.WithNShuttleCores(1) ++
  new chipyard.config.AbstractConfig)

class VMEV128D64RIQShuttleConfig extends Config(
  new saturn.shuttle.WithShuttleVectorUnit(128, 64, VectorParams.opuParams.copy(opuReadoutIssqEntries = 8)) ++
  new chipyard.config.WithSystemBusWidth(64) ++
  new shuttle.common.WithShuttleTileBeatBytes(8) ++
  new shuttle.common.WithNShuttleCores(1) ++
  new chipyard.config.AbstractConfig)

// The vector memory path with operands in the TCM (-DVME_TCM_BASE builds) and C
// in the L2: with the readout issue queue (RIQ), and with tlSplitPorts, which gives
// the vector unit's loads and stores their own TileLink edges, so loads from the
// TCM no longer share a channel with the stores going out to the L2
class VMEV256D64TCMRIQShuttleConfig extends Config(
  new shuttle.common.WithTCM(size = 256L << 10) ++
  new VMEV256D64RIQShuttleConfig)

class VMEV256D64TCMSplitShuttleConfig extends Config(
  new shuttle.common.WithTCM(size = 256L << 10) ++
  new saturn.shuttle.WithShuttleVectorUnit(256, 64, VectorParams.opuParams.copy(tlSplitPorts = true)) ++
  new chipyard.config.WithSystemBusWidth(64) ++
  new shuttle.common.WithShuttleTileBeatBytes(8) ++
  new shuttle.common.WithNShuttleCores(1) ++
  new chipyard.config.AbstractConfig)

class VMEV256D64TCMSplitRIQShuttleConfig extends Config(
  new shuttle.common.WithTCM(size = 256L << 10) ++
  new saturn.shuttle.WithShuttleVectorUnit(256, 64,
    VectorParams.opuParams.copy(tlSplitPorts = true, opuReadoutIssqEntries = 8)) ++
  new chipyard.config.WithSystemBusWidth(64) ++
  new shuttle.common.WithShuttleTileBeatBytes(8) ++
  new shuttle.common.WithNShuttleCores(1) ++
  new chipyard.config.AbstractConfig)

class VMEV1024D256ShuttleConfig extends Config(
  new saturn.shuttle.WithShuttleVectorUnit(1024, 256, VectorParams.opuParams) ++
  new chipyard.config.WithSystemBusWidth(256) ++
  new shuttle.common.WithShuttleTileBeatBytes(32) ++
  new shuttle.common.WithNShuttleCores(1) ++
  new chipyard.config.AbstractConfig)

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
