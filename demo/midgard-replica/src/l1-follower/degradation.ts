/** A named condition reported in status and metrics that never fails readiness. */
export type WatcherL1Degradation = Readonly<{
  reason: string;
  count: number;
  detail: string;
}>;
