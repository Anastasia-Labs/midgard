/**
 * Hand-written types for `forks-pool.js`. Kept plain JS/d.ts alongside
 * `vitest.js` so configs and runtime tooling can import it without a TS build.
 */

export declare const readAvailableRamGb: (
  readFile?: (path: string) => string,
) => number;

export declare const computeSafeMaxForks: (options?: {
  readonly envVar?: string;
  readonly perForkRssGb?: number;
  readonly maxCap?: number;
  readonly ciCap?: number;
  readonly minForks?: number;
  readonly reserveRamGb?: number;
  readonly cpuFraction?: number;
  readonly env?: Readonly<Record<string, string | undefined>>;
  readonly cpus?: number;
  readonly availableRamGb?: number;
}) => number;

export declare const isolatedForksPool: (options: {
  readonly maxForks: number;
  readonly heapMb?: number;
}) => {
  readonly pool: "forks";
  readonly isolate: true;
  readonly maxWorkers: number;
  readonly execArgv: string[];
};

export declare const sharedForksPool: (options: {
  readonly maxForks: number;
  readonly heapMb?: number;
}) => {
  readonly pool: "forks";
  readonly isolate: false;
  readonly maxWorkers: number;
  readonly execArgv: string[];
};
