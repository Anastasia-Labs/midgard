/**
 * Validation-trace member construction.
 *
 * The node commits a placeholder descriptor per transaction event and retains no
 * validation-machine state.
 */

import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import {
  placeholderValidationTraceDescriptorV1,
  validationTransactionCommitmentV1,
} from "@al-ft/midgard-validation/validation-machine";
import { Data as LucidData } from "@lucid-evolution/lucid";

import * as PendingBlockFinalizationsDB from "../database/pendingBlockFinalizations.js";
import { DatabaseError } from "../database/utils/common.js";
import { type ValidationTraceTransactionInput } from "./trace-events.js";

export type RetainedValidationTraceMember = {
  readonly eventKey: SDK.EventKey;
  readonly keyCbor: Buffer;
  readonly valueCbor: Buffer;
};

export type ValidationTraceBuildResult = {
  readonly validationTracesRoot: string;
  readonly validationTraceMembers: readonly RetainedValidationTraceMember[];
  readonly validationTraceCount: number;
};

/**
 * One transaction's validation-trace value bytes: the placeholder descriptor
 * for its event key, its canonical bytes and source, and its verdict. Throws
 * when the descriptor cannot be derived.
 */
export const validationTraceValueCbor = (
  input: Omit<ValidationTraceTransactionInput, "eventKey"> & {
    readonly eventKeyCbor: Buffer;
  },
): Buffer =>
  Buffer.from(
    LucidData.to(
      SDKDa.validationTraceDescriptorDataFromCore(
        placeholderValidationTraceDescriptorV1(
          {
            eventKeyCbor: input.eventKeyCbor,
            transactionCommitment: validationTransactionCommitmentV1({
              canonicalTransactionCbor: input.canonicalTransactionCbor,
              sourceKind: input.sourceKind,
            }),
          },
          input.verdict,
          input.rejectionReason,
        ),
      ),
      SDK.ValidationTraceDescriptor,
    ),
    "hex",
  );

export const validationTraceDescriptorError = (cause: unknown) =>
  new DatabaseError({
    table: PendingBlockFinalizationsDB.tableName,
    message: "Failed to derive a placeholder validation descriptor",
    cause,
  });
