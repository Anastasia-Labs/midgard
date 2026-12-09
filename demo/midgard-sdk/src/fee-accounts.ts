import { asDataType } from "@al-ft/midgard-core/lucid-data";
import {
  calculateMinLovelaceFromUTxO,
  Data,
  fromText,
  type LucidEvolution,
  toUnit,
  type UTxO,
} from "@lucid-evolution/lucid";
import { Data as EffectData, Effect } from "effect";

import {
  DataCoercionError,
  type GenericErrorFields,
  type LucidError,
  type MissingDatumError,
  OutputReferenceSchema,
  utxosAtByNFTPolicyId,
  VerificationKeyHashSchema,
} from "./common.js";
import {
  encodeLinkedListNodeView,
  FEE_ACCOUNT_NODE_ASSET_NAME_PREFIX,
  getLinkedListNodeViewFromUTxO,
  type LinkedListNodeView,
  type NodeKey,
} from "./linked-list.js";

export const FEE_ACCOUNTS_ROOT_ASSET_NAME = fromText("MIDGARD_FEE_ACCOUNTS");

export { FEE_ACCOUNT_NODE_ASSET_NAME_PREFIX };

export const FeeAccountDatumSchema = Data.Object({
  accrued_lovelace: Data.Integer(),
});
export type FeeAccountDatum = Data.Static<typeof FeeAccountDatumSchema>;
export const FeeAccountDatum = asDataType<FeeAccountDatum>(
  FeeAccountDatumSchema,
);

export const castFeeAccountDatumToData = (datum: FeeAccountDatum): unknown =>
  Data.castTo(datum, FeeAccountDatum);

export const FeeAccountsSpendRedeemerSchema = Data.Enum([
  Data.Literal("ListStateTransition"),
  Data.Object({
    CreditFees: Data.Object({
      credited_amount: Data.Integer(),
      fee_account_output_index: Data.Integer(),
      state_queue_mint_redeemer_index: Data.Integer(),
    }),
  }),
  Data.Object({
    ClaimFees: Data.Object({
      fee_account_output_index: Data.Integer(),
    }),
  }),
]);
export type FeeAccountsSpendRedeemer = Data.Static<
  typeof FeeAccountsSpendRedeemerSchema
>;
export const FeeAccountsSpendRedeemer = asDataType<FeeAccountsSpendRedeemer>(
  FeeAccountsSpendRedeemerSchema,
);

export const FeeAccountsMintRedeemerSchema = Data.Enum([
  Data.Object({
    Init: Data.Object({
      output_index: Data.Integer(),
    }),
  }),
  Data.Literal("Deinit"),
  Data.Object({
    CreateAndCredit: Data.Object({
      operator: VerificationKeyHashSchema,
      credited_amount: Data.Integer(),
      anchor_element_output_index: Data.Integer(),
      inserted_node_output_index: Data.Integer(),
      state_queue_mint_redeemer_index: Data.Integer(),
    }),
  }),
  Data.Object({
    CloseEmptyAccount: Data.Object({
      anchor_element_input_outref: OutputReferenceSchema,
      anchor_element_output_index: Data.Integer(),
    }),
  }),
]);
export type FeeAccountsMintRedeemer = Data.Static<
  typeof FeeAccountsMintRedeemerSchema
>;
export const FeeAccountsMintRedeemer = asDataType<FeeAccountsMintRedeemer>(
  FeeAccountsMintRedeemerSchema,
);

export class FeeAccountsError extends EffectData.TaggedError(
  "FeeAccountsError",
)<GenericErrorFields> {}

export type FeeAccountsFetchConfig = {
  readonly feeAccountsAddress: string;
  readonly feeAccountsPolicyId: string;
};

/**
 * A `fee_accounts` ordered linked-list element. `feeAccount` is `null` for the
 * singleton root (`MIDGARD_FEE_ACCOUNTS`).
 */
export type FeeAccountNode = {
  readonly utxo: UTxO;
  readonly datum: LinkedListNodeView;
  readonly assetName: string;
  readonly feeAccount: FeeAccountDatum | null;
};

export type MergeFeeCreditPlan =
  | {
      readonly kind: "credit-existing";
      readonly feeAccountNode: FeeAccountNode;
    }
  | {
      readonly kind: "create-and-credit";
      readonly anchorNode: FeeAccountNode;
    };

export const feeAccountAssetName = (operatorKeyHash: string): string =>
  `${FEE_ACCOUNT_NODE_ASSET_NAME_PREFIX}${operatorKeyHash.toLowerCase()}`;

export const feeAccountUnit = (
  policyId: string,
  operatorKeyHash: string,
): string => toUnit(policyId, feeAccountAssetName(operatorKeyHash));

export const feeAccountNodeFromUTxO = (
  utxo: UTxO,
  assetName: string,
): Effect.Effect<FeeAccountNode, DataCoercionError | MissingDatumError> =>
  Effect.gen(function* () {
    const datum = yield* getLinkedListNodeViewFromUTxO(utxo);
    if (datum.key === "Empty") {
      return { utxo, datum, assetName, feeAccount: null };
    }
    const feeAccount = yield* Effect.try({
      try: () => Data.castFrom(datum.data as never, FeeAccountDatum),
      catch: (cause) =>
        new DataCoercionError({
          message: "Failed decoding a fee-account node datum",
          cause,
        }),
    });
    return { utxo, datum, assetName, feeAccount };
  });

export const fetchFeeAccountNodesProgram = (
  lucid: LucidEvolution,
  config: FeeAccountsFetchConfig,
): Effect.Effect<
  readonly FeeAccountNode[],
  LucidError | DataCoercionError | MissingDatumError
> =>
  Effect.gen(function* () {
    const beacons = yield* utxosAtByNFTPolicyId(
      lucid,
      config.feeAccountsAddress,
      config.feeAccountsPolicyId,
    );
    return yield* Effect.all(
      beacons.map(({ utxo, assetName }) =>
        feeAccountNodeFromUTxO(utxo, assetName),
      ),
    );
  });

const compareLowerHexBytes = (left: string, right: string): number => {
  const a = left.toLowerCase();
  const b = right.toLowerCase();
  return a < b ? -1 : a > b ? 1 : 0;
};

export const findFeeAccountNodeByOperator = (
  nodes: readonly FeeAccountNode[],
  operatorKeyHash: string,
): FeeAccountNode | undefined => {
  const target = operatorKeyHash.toLowerCase();
  return nodes.find(
    (node) =>
      node.datum.key !== "Empty" &&
      node.datum.key.Key.key.toLowerCase() === target,
  );
};

/**
 * Validates that `node` is an authentic non-root fee-account node belonging to
 * `operatorKeyHash` and returns the normalized operator hash plus decoded datum.
 */
export const requireOperatorFeeAccountNode = (
  node: FeeAccountNode,
  operatorKeyHash: string,
): Effect.Effect<
  Readonly<{ operator: string; feeAccount: FeeAccountDatum }>,
  FeeAccountsError
> => {
  const operator = operatorKeyHash.toLowerCase();
  if (
    node.feeAccount === null ||
    node.datum.key === "Empty" ||
    node.datum.key.Key.key.toLowerCase() !== operator
  ) {
    return Effect.fail(
      new FeeAccountsError({
        message: "Provided fee-account UTxO does not belong to operator",
        cause: `operator=${operator},assetName=${node.assetName}`,
      }),
    );
  }
  return Effect.succeed({ operator, feeAccount: node.feeAccount });
};

/**
 * Checks whether `anchor` satisfies ascending-list insertion order for
 * `operatorKeyHash` (`anchor.key < operator < anchor.next`).
 */
export const isValidFeeAccountInsertAnchor = (
  anchor: FeeAccountNode,
  operatorKeyHash: string,
): boolean => {
  const target = operatorKeyHash.toLowerCase();
  const afterKey =
    anchor.datum.key === "Empty" ||
    compareLowerHexBytes(anchor.datum.key.Key.key, target) < 0;
  const beforeNext =
    anchor.datum.next === "Empty" ||
    compareLowerHexBytes(target, anchor.datum.next.Key.key) < 0;
  return afterKey && beforeNext;
};

/**
 * Finds the ascending ordered linked-list anchor element under which
 * `operatorKeyHash` should be inserted (`anchor.key < op < anchor.next`).
 */
export const findFeeAccountInsertAnchor = (
  nodes: readonly FeeAccountNode[],
  operatorKeyHash: string,
): FeeAccountNode | undefined =>
  nodes.find((node) => isValidFeeAccountInsertAnchor(node, operatorKeyHash));

/**
 * Finds the predecessor element whose `next` link equals `operatorKeyHash`
 * (the removal anchor required by `CloseEmptyAccount`).
 */
export const findFeeAccountRemoveAnchor = (
  nodes: readonly FeeAccountNode[],
  operatorKeyHash: string,
): FeeAccountNode | undefined => {
  const target = operatorKeyHash.toLowerCase();
  return nodes.find(
    (node) =>
      node.datum.next !== "Empty" &&
      node.datum.next.Key.key.toLowerCase() === target,
  );
};

/**
 * Resolves whether a fee-bearing `MergeToConfirmedStateV1` for
 * `operatorKeyHash` should credit an existing fee account or lazily insert one
 * via `CreateAndCredit`.
 */
export const resolveMergeFeeCreditPlan = (
  nodes: readonly FeeAccountNode[],
  operatorKeyHash: string,
): Effect.Effect<MergeFeeCreditPlan, FeeAccountsError> => {
  const existing = findFeeAccountNodeByOperator(nodes, operatorKeyHash);
  if (existing !== undefined) {
    return Effect.succeed({
      kind: "credit-existing",
      feeAccountNode: existing,
    });
  }
  const anchor = findFeeAccountInsertAnchor(nodes, operatorKeyHash);
  if (anchor === undefined) {
    return Effect.fail(
      new FeeAccountsError({
        message: `Failed to locate fee-accounts insertion anchor for operator ${operatorKeyHash}`,
        cause: `Inspecting ${nodes.length.toString()} authentic fee-accounts elements`,
      }),
    );
  }
  return Effect.succeed({
    kind: "create-and-credit",
    anchorNode: anchor,
  });
};

export const encodeFeeAccountNodeDatum = (
  operatorKeyHash: string,
  next: NodeKey,
  accruedLovelace: bigint,
): string =>
  encodeLinkedListNodeView({
    key: { Key: { key: operatorKeyHash.toLowerCase() } },
    next,
    data: castFeeAccountDatumToData({
      accrued_lovelace: accruedLovelace,
    }) as LinkedListNodeView["data"],
  });

export const encodeContinuedFeeAccountElementDatum = (
  node: FeeAccountNode,
  next: NodeKey,
): string =>
  encodeLinkedListNodeView({
    ...node.datum,
    next,
  });

/**
 * Returns at least `inputLovelace` (satisfying `lovelace_change >= 0` on
 * continued linked-list elements) and raises to the live min-UTxO floor when a
 * datum grows (e.g. `link: None -> Some(28B)` or larger `accrued_lovelace`).
 */
export const preserveOrRaiseFeeAccountLovelace = (
  lucid: LucidEvolution,
  address: string,
  unit: string,
  inlineDatum: string,
  inputLovelace: bigint,
): bigint => {
  const coinsPerUtxoByte = lucid.config().protocolParameters?.coinsPerUtxoByte;
  if (coinsPerUtxoByte === undefined || coinsPerUtxoByte <= 0n) {
    return inputLovelace;
  }
  const requiredMin = calculateMinLovelaceFromUTxO(coinsPerUtxoByte, {
    address,
    assets: { [unit]: 1n },
    txHash: "00".repeat(32),
    outputIndex: 0,
    datum: inlineDatum,
  });
  return requiredMin > inputLovelace ? requiredMin : inputLovelace;
};
