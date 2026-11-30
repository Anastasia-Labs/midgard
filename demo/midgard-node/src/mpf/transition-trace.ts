/**
 * Transition-trace result construction: trace roots, the native build context, and the
 * native production-root probe.
 */

export {
  applyTraceLedgerOpsToMpf,
  buildTransactionsSourceRoot,
  countedRootFromEncodedEntries,
  type NativeMpfBuildContext,
  type NativeMpfReplayBuild,
  type TransitionTraceBuildResult,
} from "./transition-trace.apply-trace-ledger-ops-to-mpf.js";
export { buildNativeRootProbe } from "./transition-trace.build-native-root-probe.js";
export {
  buildNativeTransitionTraceResult,
  type NativeRootProbeResult,
} from "./transition-trace.build-native-transition-trace-result.js";
export { buildTransitionTraceResult } from "./transition-trace.build-transition-trace-result.js";
export { buildEventToStepMembersFromTrace } from "./transition-trace.validate-transition-trace-source-events.js";
