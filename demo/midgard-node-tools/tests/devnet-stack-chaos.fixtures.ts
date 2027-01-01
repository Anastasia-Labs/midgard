import type { ChaosDeps } from "../src/devnet-stack/chaos.js";

/**
 * Fakes with a virtual clock: sleep advances it instantly. Signals and compose
 * calls are recorded, never sent unless `signalGroup` is overridden.
 */
export const fakes = (overrides: Partial<ChaosDeps> = {}) => {
  let clock = Date.parse("2026-09-30T00:00:00Z");
  const signals: { pid: number; signal: string }[] = [];
  const composeCalls: string[] = [];
  const events: Record<string, unknown>[] = [];
  const deps: ChaosDeps = {
    signalGroup: (pid, signal) => {
      signals.push({ pid, signal });
    },
    environ: () => undefined,
    compose: async (args) => {
      composeCalls.push(args.join(" "));
      return { code: 0, stderr: "" };
    },
    fetchNode: async () => ({}),
    now: () => clock,
    sleep: async (ms) => {
      clock += ms;
    },
    waitReady: async () => ({ graced: false }),
    supervisorEvents: () => events,
    readiness: async () => [],
    ...overrides,
  };
  return {
    deps,
    signals,
    composeCalls,
    events,
    advance: (ms: number) => {
      clock += ms;
    },
  };
};
