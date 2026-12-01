/**
 * Libp2p stream handlers for operator mempool gossip:
 * - `/midgard/<hubOraclePolicyId>/l2-peer/txs/v1`
 * - `/midgard/<hubOraclePolicyId>/l2-peer/inventory/v1`
 *
 * Each request is Ed25519-signed by an operator in this node's on-chain active
 * operator set, verified BEFORE optional zstd decompression, bounded by a
 * dedicated `"peer"` ingress permit pool (isolated from `/submit`), checked on
 * the submit check workers, and admitted with `submitSource: "peer"`.
 */
import { promisify } from "node:util";
import { zstdDecompress } from "node:zlib";

import {
  readSingleDaStreamFrame,
  writeDaStreamFrame,
} from "@al-ft/midgard-core/da-stream-codec";
import * as SDK from "@al-ft/midgard-sdk/operators";
import { Effect, Either, Option, Ref } from "effect";

import {
  type AdmissionCandidate,
  admitCheckedTransactions,
} from "../commands/http/checked-transaction-admission.js";
import { withSubmitIngressPermit } from "../commands/http/submission-capacity.js";
import { SUBMIT_RETRY_AFTER_SECONDS } from "../commands/http/submit.js";
import type {
  DaProducerStream,
  DaProducerStreamHandler,
} from "../da/libp2p-producer.parse-committee-peers.js";
import { daLocalSigners } from "../da/local-signers.js";
import { L2PeerShareDB } from "../database/index.js";
import { AdmissionWriter } from "../services/admission-writer.validate-options.js";
import { Globals } from "../services/globals.globals.js";
import { NodeConfig } from "../services/index.js";
import { MidgardContracts } from "../services/midgard-contracts.make-midgard-contract-runtime.js";
import type { SubmitCheckPool } from "../services/submit-check-pool.js";
import {
  decodePeerList,
  decodePeerRequestEnvelope,
  encodePeerList,
  encodePeerResponse,
  encodeSignedPeerAnswer,
  l2PeerInventoryProtocolId,
  l2PeerTxsProtocolId,
  PEER_ENCODING_IDENTITY,
  PEER_ENCODING_ZSTD,
  PEER_INVENTORY_MAX_BODY_BYTES,
  PEER_INVENTORY_MAX_FRAME_BYTES,
  PEER_INVENTORY_MAX_IDS,
  PEER_MAX_BODY_BYTES,
  PEER_MAX_FRAME_BYTES,
  PEER_TXS_MAX_BODY_BYTES,
  PEER_TXS_MAX_FRAME_BYTES,
  type PeerSigner,
  verifyPeerRequestEnvelope,
} from "./protocol.js";

const zstdDecompressAsync = promisify(zstdDecompress);

const jsonErrorFrame = (
  status: number,
  error: string,
  retryAfterSec = 0,
): Buffer =>
  encodePeerResponse({
    status,
    retryAfterSec,
    body: Buffer.from(JSON.stringify({ error }), "utf8"),
  });

const CAPACITY_REFUSALS = {
  TxAdmissionBacklogFullError: "Durable admission backlog is full",
  AdmissionWriterFullError: "Durable admission writer is full",
  AdmissionWriterStalledError: "Durable admission writes are stalled",
  AdmissionWriterShutdownError: "Durable admission writer is unavailable",
} as const;

/**
 * Verifies framing, signature (before zstd), active operator membership, and
 * bounded zstd decompression while holding a `"peer"` ingress permit.
 */
const withAuthorizedPeerFrame = <A, R>(
  rawFrame: Uint8Array,
  protocolId: string,
  maxBodyBytes: number,
  use: (body: {
    readonly bytes: Buffer;
    readonly wireBytes: Buffer;
    readonly keyHash: string;
  }) => Effect.Effect<A, Buffer, R>,
) =>
  Effect.gen(function* () {
    const nodeConfig = yield* NodeConfig;
    const contracts = yield* MidgardContracts;
    const globals = yield* Globals;
    let envelope;
    try {
      envelope = decodePeerRequestEnvelope(rawFrame);
    } catch {
      return yield* Effect.fail(
        jsonErrorFrame(400, "Malformed peer request envelope"),
      );
    }
    if (envelope.body.length > maxBodyBytes) {
      return yield* Effect.fail(
        jsonErrorFrame(
          413,
          `Peer body exceeds ${maxBodyBytes.toString()} bytes`,
        ),
      );
    }
    const permitBytes = Math.max(1, envelope.body.length);
    const result = yield* withSubmitIngressPermit({
      pool: "peer",
      maxConcurrency: nodeConfig.SUBMIT_INGRESS_MAX_CONCURRENCY,
      maxInFlightBytes:
        nodeConfig.SUBMIT_INGRESS_MAX_CONCURRENCY * PEER_MAX_BODY_BYTES,
      permitBytes,
      effect: Effect.gen(function* () {
        const keyHash = verifyPeerRequestEnvelope(
          envelope,
          protocolId,
          contracts.hubOracle.policyId,
        );
        if (keyHash === null) {
          return yield* Effect.fail(
            jsonErrorFrame(401, "Missing or invalid peer signature"),
          );
        }
        const published = yield* Ref.get(globals.OPERATOR_SET);
        const active =
          published?.set.active.some(
            (node) => SDK.nodeKeyHex(node.datum.key)?.toLowerCase() === keyHash,
          ) ?? false;
        if (!active) {
          return yield* Effect.fail(
            jsonErrorFrame(403, "Signer is not an active operator here"),
          );
        }
        let bytes = envelope.body;
        if (envelope.encoding !== PEER_ENCODING_IDENTITY) {
          if (envelope.encoding !== PEER_ENCODING_ZSTD) {
            return yield* Effect.fail(
              jsonErrorFrame(415, "Unsupported peer body encoding"),
            );
          }
          bytes = yield* Effect.tryPromise({
            try: () =>
              zstdDecompressAsync(envelope.body, {
                maxOutputLength: maxBodyBytes,
              }),
            catch: () => jsonErrorFrame(400, "Invalid zstd peer body"),
          });
        }
        return yield* use({
          bytes,
          wireBytes: envelope.body,
          keyHash,
        });
      }),
    });
    if (Option.isNone(result)) {
      return yield* Effect.fail(
        jsonErrorFrame(
          503,
          "Peer ingress capacity is full; retry later",
          SUBMIT_RETRY_AFTER_SECONDS,
        ),
      );
    }
    return result.value;
  });

const decodeOr400 = (bytes: Uint8Array, maxItems: number) =>
  Effect.try({
    try: () => decodePeerList(bytes, maxItems),
    catch: () =>
      jsonErrorFrame(400, "Body must be a canonical CBOR list of bytes"),
  });

/** Handles a single `/midgard/<policyId>/l2-peer/txs/v1` request frame. */
export const handleL2PeerTxsFrame = <R>(
  rawFrame: Uint8Array,
  wakeTxQueueProcessor: Effect.Effect<void, never, R>,
  checkPool: SubmitCheckPool | undefined,
) =>
  Effect.gen(function* () {
    if (checkPool === undefined) {
      return jsonErrorFrame(
        503,
        "Peer tx check is unavailable; retry later",
        SUBMIT_RETRY_AFTER_SECONDS,
      );
    }
    const contracts = yield* MidgardContracts;
    const protocolId = l2PeerTxsProtocolId(contracts.hubOracle.policyId);
    const { txs, outcomes, keyHash } = yield* withAuthorizedPeerFrame(
      rawFrame,
      protocolId,
      PEER_TXS_MAX_BODY_BYTES,
      ({ bytes, keyHash }) =>
        Effect.gen(function* () {
          const txs = yield* decodeOr400(bytes, PEER_INVENTORY_MAX_IDS);
          const outcomes = yield* Effect.promise(() =>
            checkPool.checkTransactions(txs),
          ).pipe(Effect.uninterruptible);
          return { txs, outcomes, keyHash };
        }),
    );

    let refused = 0;
    let verifierUnavailable = false;
    let checkUnavailable = false;
    const candidates: AdmissionCandidate[] = [];
    for (const [index, outcome] of outcomes.entries()) {
      if (outcome.kind === "unavailable") checkUnavailable = true;
      else if (outcome.kind === "failed") {
        refused++;
        yield* Effect.logError(
          `peer tx ${index.toString()} of ${txs.length.toString()} from ${keyHash}: check failed: ${outcome.detail}`,
        );
      } else if (outcome.check.ok) {
        const normalized = outcome.check.normalized;
        candidates.push(
          outcome.wireCandidate === undefined ||
            checkPool.phaseARulesKey === undefined
            ? normalized
            : {
                ...normalized,
                phaseACacheEntry: {
                  rulesKey: checkPool.phaseARulesKey,
                  wireCandidate: outcome.wireCandidate,
                },
              },
        );
      } else {
        refused++;
        if (outcome.check.status === 503) verifierUnavailable = true;
      }
    }

    const results = yield* admitCheckedTransactions({
      candidates,
      submitSource: "peer",
      wakeTxQueueProcessor,
    });
    const admittedIds: string[] = [];
    let duplicates = 0;
    let capacityRefusal: keyof typeof CAPACITY_REFUSALS | undefined;
    for (const [index, result] of results.entries()) {
      if (Either.isRight(result)) {
        if (result.right.kind === "new")
          admittedIds.push(candidates[index]!.txIdHex);
        else duplicates++;
      } else {
        refused++;
        if (
          result.left._tag !== "TxAdmissionConflictError" &&
          result.left._tag !== "AdmissionInputSpentError"
        )
          capacityRefusal ??= result.left._tag;
      }
    }
    const admitted = admittedIds.length;
    if (admitted > 0) {
      yield* Effect.logInfo(
        `Admitted ${admitted.toString()} L2 txs from peer operator ${keyHash}`,
      ).pipe(
        Effect.annotateLogs({ peerOperator: keyHash, txIds: admittedIds }),
      );
    }
    if (capacityRefusal !== undefined) {
      return jsonErrorFrame(
        503,
        CAPACITY_REFUSALS[capacityRefusal],
        SUBMIT_RETRY_AFTER_SECONDS,
      );
    }
    if (checkUnavailable) {
      return jsonErrorFrame(
        503,
        "Peer tx check is unavailable; retry later",
        SUBMIT_RETRY_AFTER_SECONDS,
      );
    }
    if (verifierUnavailable) {
      return jsonErrorFrame(
        503,
        "Signature verification is unavailable",
        SUBMIT_RETRY_AFTER_SECONDS,
      );
    }
    return encodePeerResponse({
      status: 200,
      body: Buffer.from(
        JSON.stringify({ admitted, duplicates, refused }),
        "utf8",
      ),
    });
  }).pipe(Effect.catchIf(Buffer.isBuffer, Effect.succeed));

const answerSigners = new WeakMap<object, PeerSigner>();
const answerSigner = (nodeConfig: NodeConfig["Type"]): PeerSigner => {
  let signer = answerSigners.get(nodeConfig);
  if (signer === undefined) {
    signer = daLocalSigners(nodeConfig).find(
      (local) => local.role === "operator",
    )!;
    answerSigners.set(nodeConfig, signer);
  }
  return signer;
};

/** Handles a single `/midgard/<policyId>/l2-peer/inventory/v1` request frame. */
export const handleL2PeerInventoryFrame = (rawFrame: Uint8Array) =>
  Effect.gen(function* () {
    const contracts = yield* MidgardContracts;
    const protocolId = l2PeerInventoryProtocolId(contracts.hubOracle.policyId);
    const { bytes, wireBytes } = yield* withAuthorizedPeerFrame(
      rawFrame,
      protocolId,
      PEER_INVENTORY_MAX_BODY_BYTES,
      Effect.succeed,
    );
    const ids = yield* decodeOr400(bytes, PEER_INVENTORY_MAX_IDS);
    if (ids.some((id) => id.length !== 32)) {
      return jsonErrorFrame(400, "Every id must be 32 bytes");
    }
    const writer = yield* Effect.serviceOption(AdmissionWriter);
    const missing = yield* L2PeerShareDB.missingAdmissionIds(
      Option.isSome(writer)
        ? ids.filter((id) => writer.value.pendingSince(id) === undefined)
        : ids,
    );
    const answer = encodePeerList(missing);
    return encodeSignedPeerAnswer(
      answerSigner(yield* NodeConfig),
      protocolId,
      contracts.hubOracle.policyId,
      wireBytes,
      answer,
    );
  }).pipe(
    Effect.catchIf(Buffer.isBuffer, Effect.succeed),
    Effect.catchTag("DatabaseError", () =>
      Effect.succeed(jsonErrorFrame(500, "inventory read failed")),
    ),
  );

const PEER_STREAM_READ_TIMEOUT_MS = 15_000;

class PeerStreamTimeoutError extends Error {
  constructor() {
    super("L2 peer stream read timed out");
    this.name = "PeerStreamTimeoutError";
  }
}

const withReadTimeout = async <T>(
  promise: Promise<T>,
  timeoutMs: number,
): Promise<T> => {
  let timer: NodeJS.Timeout | undefined;
  try {
    return await Promise.race([
      promise,
      new Promise<never>((_resolve, reject) => {
        timer = setTimeout(
          () => reject(new PeerStreamTimeoutError()),
          timeoutMs,
        );
        timer.unref?.();
      }),
    ]);
  } finally {
    if (timer !== undefined) clearTimeout(timer);
  }
};

const wrapStreamHandler = (
  maxFrameBytes: number,
  readTimeoutMs: number,
  handleFrame: (rawFrame: Uint8Array) => Promise<Buffer>,
): DaProducerStreamHandler => {
  return async (stream: DaProducerStream): Promise<void> => {
    let responseFrame: Buffer;
    let requestFrame: Uint8Array;
    try {
      requestFrame = await withReadTimeout(
        readSingleDaStreamFrame(stream, { maxFrameBytes }),
        readTimeoutMs,
      );
    } catch (error) {
      if (error instanceof PeerStreamTimeoutError) {
        stream.abort?.(error);
        return;
      }
      const msg = error instanceof Error ? error.message : String(error);
      const isTooLarge =
        msg.includes("exceeds maximum") || msg.includes("too large");
      responseFrame = jsonErrorFrame(
        isTooLarge ? 413 : 400,
        isTooLarge ? "Peer frame exceeds maximum size" : "Invalid peer frame",
      );
      try {
        await writeDaStreamFrame(stream, responseFrame, {
          maxFrameBytes: PEER_MAX_FRAME_BYTES,
          close: true,
        });
      } catch {
        stream.abort?.(new Error("Failed to write L2 peer response frame"));
      }
      return;
    }
    try {
      responseFrame = await handleFrame(requestFrame);
    } catch {
      responseFrame = jsonErrorFrame(500, "Internal peer handler error");
    }
    try {
      await writeDaStreamFrame(stream, responseFrame, {
        maxFrameBytes: PEER_MAX_FRAME_BYTES,
        close: true,
      });
    } catch {
      stream.abort?.(new Error("Failed to write L2 peer response frame"));
    }
  };
};

/**
 * Creates the two libp2p stream handlers (`txs` & `inventory`) ready to mount
 * on `midgard-node`'s single libp2p host (or a standalone test host).
 */
export const createL2PeerStreamHandlers = (options: {
  readonly deploymentPolicyIdHex: string;
  readonly handleTxsFrame: (rawFrame: Uint8Array) => Promise<Buffer>;
  readonly handleInventoryFrame: (rawFrame: Uint8Array) => Promise<Buffer>;
  readonly readTimeoutMs?: number;
}): ReadonlyMap<string, DaProducerStreamHandler> => {
  const readTimeoutMs = options.readTimeoutMs ?? PEER_STREAM_READ_TIMEOUT_MS;
  return new Map<string, DaProducerStreamHandler>([
    [
      l2PeerTxsProtocolId(options.deploymentPolicyIdHex),
      wrapStreamHandler(
        PEER_TXS_MAX_FRAME_BYTES,
        readTimeoutMs,
        options.handleTxsFrame,
      ),
    ],
    [
      l2PeerInventoryProtocolId(options.deploymentPolicyIdHex),
      wrapStreamHandler(
        PEER_INVENTORY_MAX_FRAME_BYTES,
        readTimeoutMs,
        options.handleInventoryFrame,
      ),
    ],
  ]);
};
