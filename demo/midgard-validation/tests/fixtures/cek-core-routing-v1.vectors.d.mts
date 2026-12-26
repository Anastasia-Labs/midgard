/**
 * Types for `cek-core-routing-v1.vectors.mjs`.
 */

export type CekCoreRoutedRow = {
  readonly mode: number;
  readonly arm: number;
  readonly tag: number;
  readonly materialTag: number;
  readonly group: number;
};

export type CekCoreRefusedRow = {
  readonly mode: number;
  readonly arm: number;
  readonly tag: number;
  readonly materialTag: number;
};

export type CekSemanticRoutedRow = {
  readonly tag: number;
  readonly materialTag: number;
  readonly group: number;
};

export type CekFailureRoutedRow = {
  readonly tag: number;
  readonly inputWords: number | null;
  readonly materialTag: number;
  readonly slot: number;
};

export type CekCoreRoutingRows = {
  readonly coreGroup: {
    readonly routed: readonly CekCoreRoutedRow[];
    readonly refused: readonly CekCoreRefusedRow[];
  };
  readonly semanticGroup: {
    readonly routed: readonly CekSemanticRoutedRow[];
    readonly refused: readonly { readonly tag: number }[];
  };
  readonly failureSlot: {
    readonly routed: readonly CekFailureRoutedRow[];
    readonly refused: readonly { readonly tag: number }[];
  };
};

export declare const routingRows: (twins: {
  readonly coreGroup: (
    mode: bigint,
    arm: number,
    builtinTag?: bigint,
    materialTag?: number,
  ) => number | undefined;
  readonly semanticGroup: (tag: bigint, materialTag?: number) => number | null;
  readonly failureSlot: (
    tag: bigint,
    inputWords: bigint | null,
    materialTag?: number,
  ) => number | undefined;
}) => CekCoreRoutingRows;
