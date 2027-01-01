import * as SDK from "@al-ft/midgard-sdk/core";
import { CML, Data } from "@lucid-evolution/lucid";

import {
  lockOutput,
  queueOutput,
} from "../state-queue/authenticated-state-queue-observation.queue-output.js";
import type { WatcherProjectionDeployment } from "./projection.js";

/**
 * Decoding one created output for the watcher projection (`projection.ts`):
 * a queue root or node, a CorrectionLock, or a `malformed` row the view
 * reports while it is live.
 */

const hexBytes = (hex: string): Buffer => Buffer.from(hex, "hex");

export type DecodedRow =
  | Readonly<{
      kind: "root" | "node";
      headerHash: Buffer | null;
      nextHeaderHash: Buffer | null;
      headerCbor: Buffer | null;
      stateQueueNodeCbor: Buffer | null;
      datumCbor: Buffer;
    }>
  | Readonly<{ kind: "lock"; datumCbor: Buffer }>
  | Readonly<{ kind: "malformed"; reason: string }>;

const describe = (error: unknown): string =>
  error instanceof Error ? error.message : String(error);

/**
 * Decodes one created output from its CBOR. Null: neither a queue nor a lock
 * output (the hub-oracle output, for example).
 */
export const decodeOutput = (
  outputCbor: Uint8Array,
  outRef: string,
  addresses: Readonly<{ stateQueue: string; correctionLock: string }>,
  deployment: WatcherProjectionDeployment,
): DecodedRow | null => {
  let output: CML.TransactionOutput | undefined;
  try {
    output = CML.TransactionOutput.from_cbor_bytes(outputCbor);
    const queue = queueOutput({
      output,
      outRef,
      stateQueueAddress: addresses.stateQueue,
      stateQueuePolicyId: deployment.stateQueueMint,
    });
    if (queue !== null) {
      if (queue.node.headerHash === null) {
        const datum = output.datum()!.as_datum()!;
        return {
          kind: "root",
          headerHash: null,
          nextHeaderHash:
            queue.nextHeaderHash === null
              ? null
              : hexBytes(queue.nextHeaderHash),
          headerCbor: null,
          stateQueueNodeCbor: null,
          datumCbor: hexBytes(datum.to_canonical_cbor_hex()),
        };
      }
      const header = queue.header!;
      return {
        kind: "node",
        headerHash: hexBytes(header.headerHash),
        nextHeaderHash:
          queue.nextHeaderHash === null ? null : hexBytes(queue.nextHeaderHash),
        headerCbor: hexBytes(header.headerCborHex),
        stateQueueNodeCbor: hexBytes(header.stateQueueNodeCborHex),
        datumCbor: hexBytes(header.linkedListDatumCborHex),
      };
    }
    const lock = lockOutput({
      output,
      outRef,
      correctionLockAddress: addresses.correctionLock,
      hubOraclePolicyId: deployment.hubOracleMint,
    });
    if (lock === null) return null;
    return {
      kind: "lock",
      datumCbor: hexBytes(Data.to(lock.datum, SDK.CorrectionLockDatum)),
    };
  } catch (error) {
    return { kind: "malformed", reason: describe(error) };
  } finally {
    output?.free();
  }
};
