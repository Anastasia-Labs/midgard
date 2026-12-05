import { MIDGARD_CONSENSUS_PROFILE_ID } from "@al-ft/midgard-core/consensus-profile";
import { daRequestResponseProtocolId } from "@al-ft/midgard-core/da-transport";
import {
  decodeCelestiaDaCommitment,
  shareCommitmentV0,
} from "@al-ft/midgard-da";
import {
  DaLibp2pRetainedDaSource,
  fetchRetainedDaPayloadByHeaderHash,
} from "@al-ft/midgard-fault-proofs/transition-trace/fetch";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import { Clock, Effect } from "effect";

import { DaPayloadsDB } from "../database/index.js";
import { ForeignBlockVerificationError } from "../mpf/verified-block-import.js";
import { ContractDeploymentIdentity } from "../services/midgard-contracts.make-midgard-contract-runtime.js";
import { sha256 } from "../sha256.js";
import {
  computeDaPayloadRoots,
  headerCommittedCounts,
  headerCommittedRoots,
  headerCounts,
  headerRoots,
  type PayloadRootSet,
  rootMismatches,
} from "../workers/commit-block-header/da-payload.compute-da-payload-roots.js";
import { resolveCelestiaDaReader } from "./da-backend.js";
import { loadDaProducerPublicationManifestFromEnv } from "./libp2p-producer.parse-da-producer-publication-manifest.js";
import { getPublicationTransport } from "./libp2p-producer.publication-transport.js";
import { decodeStoredPayload } from "./stored-payload.js";

/** Construct a retained row from the canonical header, the acquired bytes and
 * the verified body's roots and counts. The header pins the validation-trace
 * pair to the empty tree, so the row takes that pair from the body, as local
 * persist does. The caller persists the row once the block's replay reached
 * its header's root. */
export const foreignRetainedDaInsert = (
  headerHash: string,
  header: SDK.Header,
  blockTime: bigint,
  payloadBytes: Buffer,
  roots: Pick<PayloadRootSet, "validationTracesRoot">,
  counts: Pick<SDKDa.DaPayloadCounts, "validationTraceCount">,
): DaPayloadsDB.InsertInput => ({
  header_hash: Buffer.from(headerHash, "hex"),
  consensus_profile_id: MIDGARD_CONSENSUS_PROFILE_ID,
  version: 1,
  payload_cbor: payloadBytes,
  payload_sha256: sha256(payloadBytes),
  utxos_root: header.utxosRoot,
  forced_transactions_root: header.forcedTransactionsRoot,
  transactions_root: header.transactionsRoot,
  deposits_root: header.depositsRoot,
  withdrawals_root: header.withdrawalsRoot,
  transition_trace_root: header.transitionTraceRoot,
  event_to_step_root: header.eventToStepRoot,
  validation_traces_root: roots.validationTracesRoot,
  withdrawal_count: header.withdrawalCount,
  forced_transaction_count: header.forcedTransactionCount,
  l2_transaction_count: header.l2TransactionCount,
  deposit_count: header.depositCount,
  total_event_count: header.totalEventCount,
  transition_step_count: header.transitionStepCount,
  validation_trace_count: counts.validationTraceCount,
  block_start_time: new Date(Number(header.startTime)),
  block_end_time: new Date(Number(header.endTime)),
  block_time: new Date(Number(blockTime)),
});

/** Commitment verification authority: either committee-v1 geometry or celestia-v1 namespace. */
export type ForeignDaCommitmentAuthority =
  | SDKDa.DaPayloadAvailabilityAuthority
  | Readonly<{ readonly celestiaNamespace: Buffer }>;

/**
 * The block's state-queue DA commitment and optional availability challenge,
 * together with the deployment authority its commitment is verified against.
 */
export type ForeignDaBinding = Readonly<{
  daCommitment: string;
  availabilityChallenge: SDK.DaAvailabilityChallengeStatus | null;
  authority: () => ForeignDaCommitmentAuthority;
}>;

/** Verifies candidate envelope bytes against the block's on-chain `da_commitment` for either DA scheme. */
export const verifyForeignDaCommitmentBinding = (input: {
  readonly daCommitment: string;
  readonly availabilityChallenge?: SDK.DaAvailabilityChallengeStatus | null;
  readonly authority: ForeignDaCommitmentAuthority;
  readonly headerHash: string;
  readonly payload: Uint8Array;
}): boolean => {
  if ("celestiaNamespace" in input.authority) {
    try {
      const { shareCommitment } = decodeCelestiaDaCommitment(
        Buffer.from(input.daCommitment, "hex"),
      );
      return shareCommitmentV0(
        input.authority.celestiaNamespace,
        input.payload,
      ).equals(shareCommitment);
    } catch {
      return false;
    }
  }
  return (
    SDKDa.daPayloadAvailabilityBinding({
      daCommitment: input.daCommitment,
      availabilityChallenge: input.availabilityChallenge,
      authority: input.authority,
      headerHash: input.headerHash,
      payload: input.payload,
    }) === "bound"
  );
};

/** Acquire untrusted public bytes through the existing authenticated libp2p
 * transport. Peer metadata and signatures confer no block validity. A peer's
 * substituted body is skipped; only canonical-header-bound content leaves
 * this boundary, and the caller still must perform ordinary full replay.
 *
 * Every committed queue node carries a pre-commit `da_commitment`; a peer's
 * body must rebuild that commitment (`bound`), or the next peer is asked.
 * Peers are asked from `startPeer` on, wrapping round; the result names the
 * one that served. */
export const fetchForeignRetainedDa = (
  headerHash: string,
  header: SDK.Header,
  options: Readonly<{
    binding?: ForeignDaBinding;
    startPeer?: number;
  }> = {},
) =>
  Effect.gen(function* () {
    const missing = (detail: string) =>
      new ForeignBlockVerificationError({
        foreignHeaderHash: headerHash,
        reason: "missing",
        detail,
      });
    const identity = yield* ContractDeploymentIdentity;
    const { binding } = options;
    const daCommitment = binding?.daCommitment ?? "";
    const availabilityChallenge = binding?.availabilityChallenge ?? null;
    const verifyDecodedPayload = (
      payloadBytes: Buffer,
      maxBytes: number,
      authority: ForeignDaCommitmentAuthority | undefined,
      peerIndex: number,
      commitmentVerified: boolean,
    ) =>
      Effect.gen(function* () {
        if (payloadBytes.length > maxBytes)
          return yield* Effect.fail(
            missing("foreign public DA exceeds its admitted byte bound"),
          );
        const payload = yield* Effect.tryPromise(() =>
          decodeStoredPayload({
            payloadCbor: payloadBytes,
            schemaVersion: Number(SDKDa.DA_PAYLOAD_VERSION),
          }),
        );
        if (
          payload.block_body.header_hash !== headerHash ||
          (yield* SDK.hashBlockHeader(payload.block_body.header)) !== headerHash
        )
          return yield* Effect.fail(
            missing("foreign peer substituted the canonical header"),
          );
        const roots = yield* computeDaPayloadRoots(payload);
        if (
          rootMismatches(headerRoots(header), headerCommittedRoots(roots))
            .length !== 0
        )
          return yield* Effect.fail(
            missing("foreign peer body is not bound to canonical commitments"),
          );
        const body = payload.block_body;
        const counts: SDKDa.DaPayloadCounts = {
          depositCount: BigInt(body.deposits.length),
          withdrawalCount: BigInt(body.withdrawals.length),
          forcedTransactionCount: BigInt(body.forced_transactions.length),
          l2TransactionCount: BigInt(body.transactions.length),
          totalEventCount: BigInt(
            body.deposits.length +
              body.withdrawals.length +
              body.forced_transactions.length +
              body.transactions.length,
          ),
          transitionStepCount: BigInt(body.transition_trace.length),
          validationTraceCount: BigInt(body.validation_traces.length),
        };
        const committedCounts = headerCommittedCounts(counts);
        const expectedHeaderCounts = headerCounts(header);
        for (const key of Object.keys(
          counts,
        ) as (keyof SDKDa.DaPayloadCounts)[]) {
          if (
            committedCounts[key] !== expectedHeaderCounts[key] ||
            body.counts[key] !== counts[key]
          )
            return yield* Effect.fail(
              missing(
                "foreign peer counts are not bound to canonical commitments",
              ),
            );
        }
        if (
          authority !== undefined &&
          !verifyForeignDaCommitmentBinding({
            daCommitment,
            availabilityChallenge,
            authority,
            headerHash,
            payload: payloadBytes,
          })
        )
          return yield* Effect.fail(
            missing(
              "foreign peer body differs from the attested payload commitment",
            ),
          );
        return {
          payloadBytes,
          payload,
          roots,
          counts,
          bound: commitmentVerified || authority !== undefined,
          peer: peerIndex,
        };
      });

    const celestiaReader = yield* Effect.try({
      try: () => resolveCelestiaDaReader(identity),
      catch: (cause) =>
        missing(
          `foreign Celestia DA configuration unavailable: ${String(cause)}`,
        ),
    });
    if (celestiaReader !== undefined) {
      if (daCommitment.length === 0) {
        return yield* Effect.fail(
          missing(
            "foreign Celestia DA fetch requires an on-chain da_commitment",
          ),
        );
      }
      const verified = yield* Effect.tryPromise({
        try: () =>
          celestiaReader.fetch({
            headerHash,
            daCommitment: Buffer.from(daCommitment, "hex"),
            challengeStatus: null,
          }),
        catch: (cause) =>
          missing(`foreign Celestia DA fetch failed: ${String(cause)}`),
      });
      return yield* verifyDecodedPayload(
        verified.payloadEnvelopeCbor,
        celestiaReader.maxEnvelopeBytes,
        undefined,
        0,
        true,
      ).pipe(
        Effect.mapError((cause) =>
          cause instanceof ForeignBlockVerificationError
            ? cause
            : missing(
                `foreign Celestia DA verification failed: ${String(cause)}`,
              ),
        ),
      );
    }

    const manifest = yield* Effect.tryPromise({
      try: () => loadDaProducerPublicationManifestFromEnv(),
      catch: (cause) =>
        missing(
          `foreign public DA configuration unavailable: ${String(cause)}`,
        ),
    });
    if (
      identity.hubOraclePolicyId === undefined ||
      manifest.deploymentFingerprint !== identity.hubOraclePolicyId
    )
      return yield* Effect.fail(
        missing(
          "foreign public DA deployment binding differs from the active manifest",
        ),
      );
    const transport = yield* Effect.tryPromise({
      try: () => getPublicationTransport(manifest),
      catch: (cause) =>
        missing(`foreign public DA transport unavailable: ${String(cause)}`),
    });
    if (daCommitment.length === 0) {
      return yield* Effect.fail(
        missing("foreign public DA fetch requires an on-chain da_commitment"),
      );
    }
    const authority =
      binding !== undefined
        ? yield* Effect.try({
            try: () => binding.authority(),
            catch: (cause) =>
              missing(
                `the deployment's availability parameters are unavailable: ${String(cause)}`,
              ),
          })
        : undefined;
    const peers = manifest.committeePeers.map((peer, index) => ({
      peer,
      index,
    }));
    const start = (options.startPeer ?? 0) % Math.max(peers.length, 1);
    for (const { peer, index: peerIndex } of [
      ...peers.slice(start),
      ...peers.slice(0, start),
    ]) {
      // Committee nodes retain and serve the same public by-header protocol;
      // the optional retrieval role does not determine content authority.
      const source = new DaLibp2pRetainedDaSource({
        sourceId: "node-foreign-import",
        deploymentFingerprint: manifest.deploymentFingerprint,
        peers: [peer],
        timeoutMs: manifest.requestTimeoutMs,
        maxInlineResponseBytes: manifest.maxInlineResponseBytes,
        maxChunkBytes: manifest.maxChunkBytes,
        transport: {
          request: ({ protocol, payload, timeoutMs }) =>
            transport.request(
              peer,
              daRequestResponseProtocolId(
                manifest.deploymentFingerprint,
                protocol,
              ),
              payload,
              timeoutMs,
            ),
        },
      });
      const candidate = yield* Effect.either(
        Effect.tryPromise(() =>
          fetchRetainedDaPayloadByHeaderHash({
            headerHash,
            sources: [source],
            retries: 0,
          }),
        ).pipe(
          Effect.flatMap((fetched) =>
            verifyDecodedPayload(
              fetched.payloadEnvelopeCbor,
              manifest.maxPayloadBytes,
              authority,
              peerIndex,
              false,
            ),
          ),
        ),
      );
      if (candidate._tag === "Right") return candidate.right;
    }
    return yield* Effect.fail(
      missing(
        `foreign public DA unavailable or unauthenticated: ${headerHash}`,
      ),
    );
  });

/** The first wait after a failed foreign DA fetch; it doubles per failure. */
export const FOREIGN_DA_RETRY_BASE_MS = 1_000;
/** The longest wait between foreign DA fetches of one header. */
export const FOREIGN_DA_RETRY_MAX_MS = 60_000;
/** Headers the memo remembers; the oldest is forgotten past this. */
const FOREIGN_DA_MEMO_LIMIT = 1_024;

type Attempt = Readonly<{ atMs: number; failures: number }>;

/** Keeps `map` to `FOREIGN_DA_MEMO_LIMIT` keys, forgetting the oldest. */
const bounded = <V>(map: Map<string, V>) => {
  for (const oldest of map.keys()) {
    if (map.size <= FOREIGN_DA_MEMO_LIMIT) break;
    map.delete(oldest);
  }
};

/**
 * A per-header next-attempt memo for foreign DA fetches: after a failed
 * fetch, the header is not fetched again (no peer is asked) before its next
 * attempt time, which backs off exponentially from
 * `FOREIGN_DA_RETRY_BASE_MS` to `FOREIGN_DA_RETRY_MAX_MS`; a fetch that
 * succeeds forgets the header. Time is read from the Effect clock; nothing
 * sleeps: a fetch asked for early fails `missing` at once.
 *
 * `refuse` records that the replay refused the unbound copy `peer` served,
 * so the header's next fetch starts at the peer after it.
 */
export const foreignDaFetchMemo = () => {
  const attempts = new Map<string, Attempt>();
  const startPeers = new Map<string, number>();
  const fetch = (
    headerHash: string,
    header: SDK.Header,
    binding?: ForeignDaBinding,
  ) =>
    Effect.gen(function* () {
      const now = yield* Clock.currentTimeMillis;
      const last = attempts.get(headerHash);
      if (last !== undefined && now < last.atMs)
        return yield* Effect.fail(
          new ForeignBlockVerificationError({
            foreignHeaderHash: headerHash,
            reason: "missing",
            detail: `foreign public DA fetch of ${headerHash} backs off ${(last.atMs - now).toString()} ms after ${last.failures.toString()} failed attempts`,
          }),
        );
      const fetched = yield* Effect.either(
        fetchForeignRetainedDa(headerHash, header, {
          ...(binding === undefined ? {} : { binding }),
          startPeer: startPeers.get(headerHash) ?? 0,
        }),
      );
      if (fetched._tag === "Right") {
        attempts.delete(headerHash);
        return fetched.right;
      }
      const failures = (last?.failures ?? 0) + 1;
      attempts.delete(headerHash);
      attempts.set(headerHash, {
        atMs:
          (yield* Clock.currentTimeMillis) +
          Math.min(
            FOREIGN_DA_RETRY_BASE_MS * 2 ** Math.min(failures - 1, 30),
            FOREIGN_DA_RETRY_MAX_MS,
          ),
        failures,
      });
      bounded(attempts);
      return yield* Effect.fail(fetched.left);
    });
  const refuse = (headerHash: string, peer: number) => {
    startPeers.delete(headerHash);
    startPeers.set(headerHash, peer + 1);
    bounded(startPeers);
  };
  return Object.assign(fetch, { refuse });
};
