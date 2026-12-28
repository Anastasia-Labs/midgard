import { encodeDaBlockBytes } from "@al-ft/midgard-core/da-blob";
import { maxDaBlockEntryBytes } from "@al-ft/midgard-core/da-payload-sizing";
import { formatUnknownError } from "@al-ft/midgard-core/error-format";
import {
  type DaBlobClient,
  daBlobClientCommitProof,
} from "@al-ft/midgard-da/blob-client";
import * as SDKCore from "@al-ft/midgard-sdk/core";
import { Data as LucidData } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import {
  resolveMaxDaEnvelopeBytes,
  resolveSequencerDaPublisher,
} from "../../da/da-backend.js";
import { storeSealedBlock } from "../../da/retained-block.js";
import {
  DepositsDB,
  ForcedTransactionsDB,
  PendingBlockFinalizationsDB,
  TxUtils as TxTable,
  WithdrawalsDB,
} from "../../database/index.js";
import { DatabaseError } from "../../database/utils/common.js";
import { Columns as TxColumns } from "../../database/utils/tx.js";
import { NodeConfig } from "../../services/config.make-config.js";
import type { Database } from "../../services/database.js";
import { Lucid } from "../../services/lucid.js";
import type { ContractDeploymentIdentityValue } from "../../services/midgard-contracts.load-reference-script-auth-validator.js";
import type { CommitDaFrameMeasurement } from "../utils/commit-block-planner.commit-scheduler-evidence-key.js";
import {
  allCommitDaEntries,
  type CommitDaEntries,
  commitDaEntries,
  commitDaEntryBytes,
  type DaPayloadBlockContent,
} from "../utils/commit-da-entries.js";
import type { PrepareDaCommitProofFn } from "./build-unsigned-tx.types.js";

export const DA_FRAME_REFUSAL_MESSAGE =
  "Refusing to prepare or submit a block whose DA entries cannot fit the block limit";

export const daFrameRefusal = (
  bytes: number,
  limit: number,
  headerHash?: string,
) =>
  new DatabaseError({
    table: PendingBlockFinalizationsDB.tableName,
    message: DA_FRAME_REFUSAL_MESSAGE,
    cause: `header_hash=${headerHash ?? "unbuilt"},entry_bytes=${bytes.toString()},effective_inner_limit=${limit.toString()}`,
  });

export const assertPreSubmitDaPayloadSize = (block: {
  readonly headerHash: string;
  readonly content: CommitDaEntries;
  readonly deploymentIdentity?: ContractDeploymentIdentityValue;
  readonly maxFrameBytes?: number;
  readonly measuredBytes?: number;
}): Effect.Effect<number, DatabaseError, NodeConfig> =>
  Effect.gen(function* () {
    const config = yield* NodeConfig;
    const limit = maxDaBlockEntryBytes(
      block.maxFrameBytes ??
        resolveMaxDaEnvelopeBytes(block.deploymentIdentity, config),
    );
    const bytes = block.measuredBytes ?? commitDaEntryBytes(block.content);
    if (bytes > limit) {
      return yield* Effect.fail(daFrameRefusal(bytes, limit, block.headerHash));
    }
    return bytes;
  });

/** Measurement before the live header is built. The header arrives on L1
 * and contributes no entry bytes. */
export const measureCommitDaPayloadUpperBound = (
  content: DaPayloadBlockContent,
  normalDaSavings = 0,
): Effect.Effect<
  (CommitDaFrameMeasurement & { readonly entries: CommitDaEntries }) | undefined
> =>
  commitDaEntries(content).pipe(
    Effect.map((entries) => ({
      entries,
      innerBytesUpperBound: commitDaEntryBytes(entries) - normalDaSavings,
      acceptedTxCount: entries.transactions.length,
    })),
    Effect.catchAll((cause) =>
      Effect.as(
        Effect.logWarning(
          `commit_da_frame_measurement=unavailable cause=${formatUnknownError(cause)}`,
        ),
        undefined,
      ),
    ),
  );

export const assertCommitInputsWithinBlockEndTime = ({
  blockEndTimeMs,
  processedMempoolTxs = [],
  includedDepositEntries,
  includedForcedTransactionEntries,
  includedWithdrawalEntries,
}: {
  readonly blockEndTimeMs: number;
  readonly processedMempoolTxs?: readonly TxTable.EntryWithTimeStamp[];
  readonly includedDepositEntries: readonly DepositsDB.Entry[];
  readonly includedForcedTransactionEntries: readonly ForcedTransactionsDB.Entry[];
  readonly includedWithdrawalEntries: readonly WithdrawalsDB.Entry[];
}): Effect.Effect<void, DatabaseError> =>
  Effect.gen(function* () {
    const violations = [
      ...processedMempoolTxs
        .filter(
          (entry) => entry[TxColumns.TIMESTAMPTZ].getTime() > blockEndTimeMs,
        )
        .map(
          (entry) =>
            `tx:${entry[TxColumns.TX_ID].toString("hex")}@${entry[
              TxColumns.TIMESTAMPTZ
            ].toISOString()}`,
        ),
      ...includedDepositEntries
        .filter(
          (entry) =>
            entry[DepositsDB.Columns.INCLUSION_TIME].getTime() > blockEndTimeMs,
        )
        .map(
          (entry) =>
            `deposit:${entry[DepositsDB.Columns.ID].toString("hex")}@${entry[
              DepositsDB.Columns.INCLUSION_TIME
            ].toISOString()}`,
        ),
      ...includedForcedTransactionEntries
        .filter(
          (entry) =>
            entry[ForcedTransactionsDB.Columns.INCLUSION_TIME].getTime() >
            blockEndTimeMs,
        )
        .map(
          (entry) =>
            `forced:${entry[ForcedTransactionsDB.Columns.TX_ORDER_ID].toString(
              "hex",
            )}@${entry[
              ForcedTransactionsDB.Columns.INCLUSION_TIME
            ].toISOString()}`,
        ),
      ...includedWithdrawalEntries
        .filter(
          (entry) =>
            entry[WithdrawalsDB.Columns.INCLUSION_TIME].getTime() >
            blockEndTimeMs,
        )
        .map(
          (entry) =>
            `withdrawal:${entry[WithdrawalsDB.Columns.ID].toString(
              "hex",
            )}@${entry[WithdrawalsDB.Columns.INCLUSION_TIME].toISOString()}`,
        ),
    ];
    if (violations.length > 0) {
      return yield* Effect.fail(
        new DatabaseError({
          table: PendingBlockFinalizationsDB.tableName,
          message:
            "Refusing to prepare a pending commit journal with inputs after the block end-time",
          cause: `block_end_time_ms=${blockEndTimeMs.toString()},violations=${violations.join(",")}`,
        }),
      );
    }
  });

/** The committee seals over the round's channel. Whole-block backends cut
 * once here and retain the same bytes they publish. */
export const publishCommitDaPayload = (input: {
  readonly contracts: Pick<
    SDKCore.MidgardValidators,
    "daParamsGovernor" | "daBondPool" | "daVerifier"
  >;
  readonly deploymentIdentity?: ContractDeploymentIdentityValue;
  readonly hubOraclePolicyId?: string;
  readonly headerHash: string;
  readonly header: SDKCore.Header;
  readonly blockTimeMs: number;
  readonly content: CommitDaEntries;
  readonly seal?: DaBlobClient["seal"];
}): Effect.Effect<
  { readonly daCommitProof: SDKCore.DaCommitProof },
  DatabaseError,
  Lucid | NodeConfig | Database
> =>
  Effect.gen(function* () {
    const header = Buffer.from(
      LucidData.to(input.header, SDKCore.Header),
      "hex",
    );
    const failed = (cause: unknown) =>
      new DatabaseError({
        table: PendingBlockFinalizationsDB.tableName,
        message: "Failed to publish DA block before L1 commit",
        cause,
      });
    const { seal } = input;
    if (seal !== undefined) {
      const proof = yield* Effect.tryPromise({
        try: (signal) =>
          seal(
            { header, blockTimeMs: input.blockTimeMs, ...input.content },
            signal,
          ),
        catch: failed,
      });
      return {
        daCommitProof: daBlobClientCommitProof(
          proof,
          input.contracts.daVerifier.withdrawalScriptHash,
        ),
      };
    }
    const lucid = yield* Lucid;
    const { bytes, daCommitProof, deploymentIdentity } =
      yield* Effect.tryPromise({
        try: async (signal) => {
          const publisher = await resolveSequencerDaPublisher({
            contracts: input.contracts,
            deploymentIdentity: input.deploymentIdentity,
            hubOraclePolicyId: input.hubOraclePolicyId,
            lucid: lucid.api,
          });
          const bytes = await encodeDaBlockBytes(
            allCommitDaEntries(input.content),
          );
          const daCommitProof = await publisher.publish(
            {
              headerHash: input.headerHash,
              blockTimeMs: input.blockTimeMs,
              payloadEnvelopeCbor: bytes,
            },
            { signal },
          );
          return {
            bytes,
            daCommitProof,
            deploymentIdentity: publisher.deploymentIdentity,
          };
        },
        catch: failed,
      });
    yield* storeSealedBlock({
      headerHash: Buffer.from(input.headerHash, "hex"),
      header,
      blockTime: new Date(input.blockTimeMs),
      deploymentFingerprint: Buffer.from(deploymentIdentity, "hex"),
      bytes,
    });
    return { daCommitProof };
  });

export const makePrepareDaCommitProof =
  <FrameErr = never, FrameR = never, HookErr = never>(input: {
    readonly contracts: SDKCore.MidgardValidators;
    readonly deploymentIdentity?: ContractDeploymentIdentityValue;
    readonly hubOraclePolicyId?: string;
    readonly content: CommitDaEntries;
    readonly measuredBytes?: number;
    readonly seal?: DaBlobClient["seal"];
    readonly processedMempoolTxs?: readonly TxTable.EntryWithTimeStamp[];
    readonly includedDepositEntries: readonly DepositsDB.Entry[];
    readonly includedForcedTransactionEntries: readonly ForcedTransactionsDB.Entry[];
    readonly includedWithdrawalEntries: readonly WithdrawalsDB.Entry[];
    readonly afterDaFrameAccepted?: Effect.Effect<void, HookErr>;
    readonly onDaFrameRefusal?: (
      error: DatabaseError,
    ) => Effect.Effect<never, DatabaseError | FrameErr, FrameR>;
  }): PrepareDaCommitProofFn<
    DatabaseError | FrameErr | HookErr,
    Lucid | NodeConfig | Database | FrameR
  > =>
  ({ headerHash, header, blockEndTimeMs, blockTimeMs }) =>
    Effect.gen(function* () {
      const frameCheck = assertPreSubmitDaPayloadSize({
        headerHash,
        content: input.content,
        measuredBytes: input.measuredBytes,
        deploymentIdentity: input.deploymentIdentity,
      });
      yield* input.onDaFrameRefusal === undefined
        ? frameCheck
        : frameCheck.pipe(
            Effect.catchTag("DatabaseError", input.onDaFrameRefusal),
          );
      if (input.afterDaFrameAccepted !== undefined) {
        yield* input.afterDaFrameAccepted;
      }
      yield* assertCommitInputsWithinBlockEndTime({
        blockEndTimeMs,
        processedMempoolTxs: input.processedMempoolTxs,
        includedDepositEntries: input.includedDepositEntries,
        includedForcedTransactionEntries:
          input.includedForcedTransactionEntries,
        includedWithdrawalEntries: input.includedWithdrawalEntries,
      });
      return yield* publishCommitDaPayload({
        contracts: input.contracts,
        deploymentIdentity: input.deploymentIdentity,
        hubOraclePolicyId: input.hubOraclePolicyId,
        headerHash,
        header,
        blockTimeMs,
        content: input.content,
        seal: input.seal,
      });
    });
