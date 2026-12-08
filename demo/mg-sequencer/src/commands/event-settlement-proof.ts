import { outRefLabel } from "@al-ft/midgard-core/out-ref";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import { Data as LucidData, type UTxO } from "@lucid-evolution/lucid";
import { Data as EffectData, Effect, Option } from "effect";

import * as DepositsDB from "../database/deposits.js";
import * as ForcedTransactionsDB from "../database/forcedTransactions.js";
import { DatabaseError } from "../database/utils/common.js";
import * as WithdrawalsDB from "../database/withdrawals.js";
// Through the mpf barrel on purpose: tests/settlement-worker-module-graph.test.ts
// checks that the settlement worker's graph, on this path through
// mpf/event-window.*, stays off the fault-proofs root barrel.
import { keyValuePhasRootAndProof, MpfError } from "../mpf/index.js";
import { Database } from "../services/index.js";
import { readConfirmedMmrLeaves } from "../services/landed-state-queue.js";
import { Lucid } from "../services/lucid.js";
import { MidgardContracts } from "../services/midgard-contracts.make-midgard-contract-runtime.js";
import { parseEventId } from "./command-utils.js";

export type EventKind = "deposit" | "withdrawal" | "tx-order";

export type EventSettlementProofLookup = {
  readonly kind: EventKind;
  readonly eventId: Buffer;
};

export type EventSettlementProofResolution =
  | {
      readonly kind: "deposit";
      readonly eventId: string;
      readonly headerHash: string;
      readonly confirmedStateRefInput: UTxO;
      readonly confirmedEndTime: bigint;
      readonly status: DepositsDB.Status;
      readonly entry: DepositsDB.Entry;
    }
  | {
      readonly kind: "withdrawal";
      readonly eventId: string;
      readonly headerHash: string;
      readonly confirmedStateRefInput: UTxO;
      readonly blockProof: SDK.EventBlockProof;
      readonly root: string;
      readonly proof: SDK.RawRootMembershipProof;
      readonly proofCbor: string;
      readonly status: WithdrawalsDB.Status;
      readonly validity: WithdrawalsDB.Validity | null;
      readonly entry: WithdrawalsDB.Entry;
    }
  | {
      readonly kind: "tx-order";
      readonly eventId: string;
      readonly headerHash: string;
      readonly confirmedStateRefInput: UTxO;
      readonly blockProof: SDK.EventBlockProof;
      readonly root: string;
      readonly proof: SDK.RawRootMembershipProof;
      readonly proofCbor: string;
      readonly status: ForcedTransactionsDB.Status;
      readonly validity: SDK.MidgardTxValidity;
      readonly entry: ForcedTransactionsDB.Entry;
    };

export type WithdrawalSettlementProofResolution = Extract<
  EventSettlementProofResolution,
  { readonly kind: "withdrawal" }
>;

export type SerializedEventSettlementProofResolution = {
  readonly kind: EventKind;
  readonly eventId: string;
  readonly headerHash: string;
  readonly confirmedStateOutRef: string;
  readonly root?: string;
  readonly proofCbor?: string;
  readonly blockProof?: SDK.EventBlockProofJson;
  readonly status: string;
  readonly validity?: string | null;
};

export class EventSettlementProofError extends EffectData.TaggedError(
  "EventSettlementProofError",
)<{
  readonly message: string;
  readonly cause: unknown;
}> {}

export const parseEventSettlementProofLookup = ({
  kind,
  eventId,
}: {
  readonly kind: string;
  readonly eventId: string;
}): EventSettlementProofLookup => {
  const normalizedKind = kind.trim().toLowerCase();
  if (
    normalizedKind !== "deposit" &&
    normalizedKind !== "withdrawal" &&
    normalizedKind !== "tx-order"
  ) {
    throw new Error(
      '--kind must be either "deposit", "withdrawal", or "tx-order".',
    );
  }
  return {
    kind: normalizedKind as EventKind,
    eventId: parseEventId(eventId, "--event-id"),
  };
};

const requireProjectedHeaderHash = (
  kind: EventKind,
  eventId: Buffer,
  headerHash: Buffer | null,
): Effect.Effect<Buffer, EventSettlementProofError> =>
  headerHash === null
    ? Effect.fail(
        new EventSettlementProofError({
          message: `${kind} event has not been assigned to a block header`,
          cause: { eventId: eventId.toString("hex") },
        }),
      )
    : Effect.succeed(headerHash);

const fetchConfirmedStateRefInput = (): Effect.Effect<
  { readonly utxo: UTxO; readonly state: SDK.ConfirmedState },
  EventSettlementProofError | SDK.LucidError,
  Lucid | MidgardContracts
> =>
  Effect.gen(function* () {
    const { api: lucid } = yield* Lucid;
    const contracts = yield* MidgardContracts;
    const { utxo, state } = yield* SDKStateQueue.fetchConfirmedStateUTxOProgram(
      lucid,
      {
        stateQueueAddress: contracts.stateQueue.spendingScriptAddress,
        stateQueuePolicyId: contracts.stateQueue.policyId,
      },
    ).pipe(
      Effect.mapError((cause) =>
        cause instanceof SDK.LucidError
          ? cause
          : new EventSettlementProofError({
              message: "Failed to resolve state-queue confirmed-state UTxO",
              cause,
            }),
      ),
    );
    return { utxo: utxo.utxo, state };
  });

const resolveConfirmedBlockProof = (
  headerHash: Buffer,
): Effect.Effect<
  {
    readonly confirmedStateRefInput: UTxO;
    readonly confirmedState: SDK.ConfirmedState;
    readonly blockProof: SDK.EventBlockProof;
  },
  EventSettlementProofError | SDK.LucidError,
  Database | Lucid | MidgardContracts
> =>
  Effect.gen(function* () {
    const confirmed = yield* fetchConfirmedStateRefInput();
    const leaves = yield* readConfirmedMmrLeaves().pipe(
      Effect.mapError(
        (cause) =>
          new EventSettlementProofError({
            message: "Failed to read confirmed MMR leaves",
            cause,
          }),
      ),
    );
    const headerHashHex = headerHash.toString("hex");
    const leafIndex = leaves.findIndex(
      (leaf) => leaf.headerHash === headerHashHex,
    );
    if (leafIndex < 0) {
      return yield* Effect.fail(
        new EventSettlementProofError({
          message: "Header hash is not yet merged into ConfirmedState MMR",
          cause: { headerHash: headerHashHex, leafCount: leaves.length },
        }),
      );
    }
    const blockProof = SDK.buildEventBlockProof(leaves, leafIndex);
    if (!SDK.mmrVerifyEventBlockProof(confirmed.state.mmrRoot, blockProof)) {
      return yield* Effect.fail(
        new EventSettlementProofError({
          message:
            "Local confirmed MMR proof does not verify against live ConfirmedState.mmr_root",
          cause: {
            headerHash: headerHashHex,
            onChainMmrRoot: confirmed.state.mmrRoot,
            onChainCount: confirmed.state.eventBlocksCount.toString(),
            localCount: leaves.length,
          },
        }),
      );
    }
    return {
      confirmedStateRefInput: confirmed.utxo,
      confirmedState: confirmed.state,
      blockProof,
    };
  });

const rootProofError = (
  message: string,
  cause: unknown,
): EventSettlementProofError =>
  new EventSettlementProofError({ message, cause });

const buildSourceMembershipProof = ({
  domain,
  expectedRoot,
  entries,
  targetKey,
  label,
}: {
  readonly domain: SDK.RootDomain;
  readonly expectedRoot: string;
  readonly entries: readonly { readonly key: Buffer; readonly value: Buffer }[];
  readonly targetKey: Buffer;
  readonly label: string;
}): Effect.Effect<
  SDK.RawRootMembershipProof,
  EventSettlementProofError | MpfError
> =>
  Effect.gen(function* () {
    const matchingEntry = entries.find((entry) => entry.key.equals(targetKey));
    if (matchingEntry === undefined) {
      return yield* Effect.fail(
        rootProofError(`${label} event is not present in projected root`, {
          eventId: targetKey.toString("hex"),
        }),
      );
    }

    const { phasRoot, count, proof } = yield* keyValuePhasRootAndProof(
      entries.map((entry) => entry.key),
      entries.map((entry) => entry.value),
      targetKey,
    );
    const root = yield* SDK.commitCountedRootProgram({
      domain,
      phasRoot,
      count,
    }).pipe(
      Effect.mapError((cause) =>
        MpfError.phasRoot(
          new Error("Failed to commit authenticated root count", { cause }),
        ),
      ),
    );
    if (root !== expectedRoot) {
      return yield* Effect.fail(
        rootProofError(
          `Recomputed ${label} root does not match ConfirmedState MMR block leaf`,
          {
            expected: expectedRoot,
            actual: root,
            phasRoot,
            count: count.toString(),
          },
        ),
      );
    }

    return {
      domain,
      root,
      phas_root: phasRoot,
      count,
      key: matchingEntry.key.toString("hex"),
      value: matchingEntry.value.toString("hex"),
      proof,
    };
  });

export const resolveEventSettlementProofProgram = (
  lookup: EventSettlementProofLookup,
): Effect.Effect<
  EventSettlementProofResolution,
  DatabaseError | EventSettlementProofError | MpfError | SDK.LucidError,
  Database | Lucid | MidgardContracts
> =>
  Effect.gen(function* () {
    if (lookup.kind === "deposit") {
      const maybeEntry = yield* DepositsDB.retrieveByEventId(lookup.eventId);
      if (Option.isNone(maybeEntry)) {
        return yield* Effect.fail(
          new EventSettlementProofError({
            message: "Deposit event not found",
            cause: lookup.eventId.toString("hex"),
          }),
        );
      }
      const entry = maybeEntry.value;
      const headerHash = yield* requireProjectedHeaderHash(
        "deposit",
        lookup.eventId,
        entry[DepositsDB.Columns.PROJECTED_HEADER_HASH],
      );
      const confirmed = yield* fetchConfirmedStateRefInput();
      const inclusionTimeMs = BigInt(
        entry[DepositsDB.Columns.INCLUSION_TIME].getTime(),
      );
      if (inclusionTimeMs > confirmed.state.endTime) {
        return yield* Effect.fail(
          new EventSettlementProofError({
            message: "Deposit inclusion_time is after ConfirmedState.end_time",
            cause: {
              eventId: lookup.eventId.toString("hex"),
              inclusionTimeMs: inclusionTimeMs.toString(),
              confirmedEndTime: confirmed.state.endTime.toString(),
            },
          }),
        );
      }
      return {
        kind: "deposit",
        eventId: lookup.eventId.toString("hex"),
        headerHash: headerHash.toString("hex"),
        confirmedStateRefInput: confirmed.utxo,
        confirmedEndTime: confirmed.state.endTime,
        status: entry[DepositsDB.Columns.STATUS],
        entry,
      };
    }

    if (lookup.kind === "withdrawal") {
      const maybeEntry = yield* WithdrawalsDB.retrieveByEventId(lookup.eventId);
      if (Option.isNone(maybeEntry)) {
        return yield* Effect.fail(
          new EventSettlementProofError({
            message: "Withdrawal event not found",
            cause: lookup.eventId.toString("hex"),
          }),
        );
      }
      const entry = maybeEntry.value;
      const headerHash = yield* requireProjectedHeaderHash(
        "withdrawal",
        lookup.eventId,
        entry[WithdrawalsDB.Columns.PROJECTED_HEADER_HASH],
      );
      const entries =
        yield* WithdrawalsDB.retrieveByProjectedHeaderHash(headerHash);
      const keyValues = yield* Effect.forEach(
        entries,
        WithdrawalsDB.toRootKeyValue,
      );
      const { confirmedStateRefInput, blockProof } =
        yield* resolveConfirmedBlockProof(headerHash);
      const proof = yield* buildSourceMembershipProof({
        domain: SDK.ROOT_DOMAINS.withdrawals,
        expectedRoot: blockProof.withdrawalsRoot,
        entries: keyValues,
        targetKey: lookup.eventId,
        label: "withdrawal",
      });
      return {
        kind: "withdrawal",
        eventId: lookup.eventId.toString("hex"),
        headerHash: headerHash.toString("hex"),
        confirmedStateRefInput,
        blockProof,
        root: proof.root,
        proof,
        proofCbor: LucidData.to(proof, SDK.RawRootMembershipProof),
        status: entry[WithdrawalsDB.Columns.STATUS],
        validity: entry[WithdrawalsDB.Columns.VALIDITY],
        entry,
      };
    }

    const maybeEntry = yield* ForcedTransactionsDB.retrieveByTxOrderId(
      lookup.eventId,
    );
    if (Option.isNone(maybeEntry)) {
      return yield* Effect.fail(
        new EventSettlementProofError({
          message: "Tx-order event not found",
          cause: lookup.eventId.toString("hex"),
        }),
      );
    }
    const entry = maybeEntry.value;
    const headerHash = yield* requireProjectedHeaderHash(
      "tx-order",
      lookup.eventId,
      entry[ForcedTransactionsDB.Columns.PROJECTED_HEADER_HASH],
    );
    const entries =
      yield* ForcedTransactionsDB.retrieveByProjectedHeaderHash(headerHash);
    const { confirmedStateRefInput, blockProof } =
      yield* resolveConfirmedBlockProof(headerHash);
    const proof = yield* buildSourceMembershipProof({
      domain: SDK.ROOT_DOMAINS.forcedTransactionsV1,
      expectedRoot: blockProof.forcedTransactionsRoot,
      entries: entries.map(ForcedTransactionsDB.toRootKeyValue),
      targetKey: lookup.eventId,
      label: "tx-order",
    });
    return {
      kind: "tx-order",
      eventId: lookup.eventId.toString("hex"),
      headerHash: headerHash.toString("hex"),
      confirmedStateRefInput,
      blockProof,
      root: proof.root,
      proof,
      proofCbor: LucidData.to(proof, SDK.RawRootMembershipProof),
      status: entry[ForcedTransactionsDB.Columns.STATUS],
      validity: ForcedTransactionsDB.operatorValidityOfEntry(entry),
      entry,
    };
  });

export { resolveWithdrawalProofsBatchProgram } from "./event-settlement-proof.batch.js";

export const serializeEventSettlementProofResolution = (
  resolution: EventSettlementProofResolution,
): SerializedEventSettlementProofResolution => ({
  kind: resolution.kind,
  eventId: resolution.eventId,
  headerHash: resolution.headerHash,
  confirmedStateOutRef: outRefLabel(resolution.confirmedStateRefInput),
  ...(resolution.kind === "deposit"
    ? {}
    : {
        root: resolution.root,
        proofCbor: resolution.proofCbor,
        blockProof: SDK.eventBlockProofToJson(resolution.blockProof),
        validity: resolution.validity,
      }),
  status: resolution.status,
});
