/**
 * A foreign block's DA payload for the replayer: the node's retained copy,
 * or a fetch over the public DA transport (through the replayer's backoff
 * memo). A retained copy that no longer verifies is deleted and fetched
 * again, and the block waits as `da_refetch_pending` until a refetch is
 * served. Once the block's queue node carries an availability commitment, a
 * retained copy that does not rebuild it is such a copy, and a fetched one
 * must rebuild it.
 */

import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import { Effect, Option } from "effect";

import {
  type ForeignDaBinding,
  type foreignDaFetchMemo,
  verifyForeignDaCommitmentBinding,
} from "../da/foreign-retained-da.js";
import { fetchedBlock, readManifestBytes } from "../da/retained-block.js";
import { BlockManifestsDB, BlockRetentionDB } from "../database/index.js";
import { withFollowerWrite } from "../services/follower-write-gate.js";
import { Verdict } from "./replay-foreign.verdict.js";

export type FetchDa = ReturnType<typeof foreignDaFetchMemo>;

/**
 * Headers whose retained payload failed verification and was deleted,
 * with why, until a refetch is served. Bounded like the fetch memo.
 */
export type Refetching = Map<string, string>;
const REFETCHING_LIMIT = 1_024;

/**
 * A retained row that no longer verifies is local corruption, not the
 * block's fault: it is deleted and the payload fetched again. Until a
 * refetch is served the block waits as `da_refetch_pending`.
 */
const discardCorrupt = (
  fetchDa: FetchDa,
  refetching: Refetching,
  headerHash: string,
  header: SDK.Header,
  blockTime: bigint,
  binding: ForeignDaBinding | undefined,
  why: string,
) =>
  Effect.gen(function* () {
    yield* Effect.logWarning(
      `deleting the retained DA payload of ${headerHash} to refetch it: ${why}`,
    );
    yield* withFollowerWrite(
      BlockRetentionDB.removeByHeaderHash(Buffer.from(headerHash, "hex")),
    );
    refetching.delete(headerHash);
    refetching.set(headerHash, why);
    for (const oldest of refetching.keys()) {
      if (refetching.size <= REFETCHING_LIMIT) break;
      refetching.delete(oldest);
    }
    return yield* fetched(
      fetchDa,
      refetching,
      headerHash,
      header,
      blockTime,
      binding,
    );
  });

/** Fetches the payload; while a refetch is owed, a failure says so. */
const fetched = (
  fetchDa: FetchDa,
  refetching: Refetching,
  headerHash: string,
  header: SDK.Header,
  blockTime: bigint,
  binding: ForeignDaBinding | undefined,
) =>
  fetchDa(headerHash, header, binding).pipe(
    Effect.mapError((error) => {
      const why = refetching.get(headerHash);
      return why === undefined
        ? error
        : new Verdict(
            "da_refetch_pending",
            `the retained DA payload was deleted (${why}); refetch: ${error.detail}`,
          );
    }),
    Effect.map((acquired) => {
      refetching.delete(headerHash);
      return {
        view: acquired.view,
        verifiedRoots: acquired.roots,
        bound: acquired.bound,
        acquired: fetchedBlock(
          headerHash,
          header,
          blockTime,
          acquired.payloadBytes,
        ),
      };
    }),
  );

/**
 * The block's DA payload, the row to retain if it was fetched, whether its
 * queue node's availability commitment binds it.
 */
export const payloadOf = (
  fetchDa: FetchDa,
  refetching: Refetching,
  headerHash: string,
  header: SDK.Header,
  blockTime: bigint,
  binding?: ForeignDaBinding,
) =>
  Effect.gen(function* () {
    const stored = yield* BlockManifestsDB.get(Buffer.from(headerHash, "hex"));
    if (stored === undefined)
      return yield* fetched(
        fetchDa,
        refetching,
        headerHash,
        header,
        blockTime,
        binding,
      );
    const corrupt = (why: string) =>
      discardCorrupt(
        fetchDa,
        refetching,
        headerHash,
        header,
        blockTime,
        binding,
        why,
      );
    const bytes = yield* readManifestBytes(stored);
    if (Option.isNone(bytes))
      return yield* corrupt("a stored blob is missing or corrupt");
    const view = yield* Effect.either(
      Effect.tryPromise(() => SDKDa.decodeDaBlockView(bytes.value)),
    );
    if (view._tag === "Left")
      return yield* corrupt(`it does not decode: ${String(view.left)}`);
    const bound = binding !== undefined && binding.daCommitment.length > 0;
    if (
      bound &&
      !verifyForeignDaCommitmentBinding({
        daCommitment: binding.daCommitment,
        availabilityChallenge: binding.availabilityChallenge,
        authority: yield* Effect.try({
          try: () => binding.authority(),
          catch: (cause) =>
            new Verdict(
              "missing",
              `the deployment's DA commitment authority is unavailable: ${String(cause)}`,
            ),
        }),
        headerHash,
        payload: bytes.value,
      })
    )
      return yield* corrupt("it differs from the attested payload commitment");
    return {
      view: view.right,
      verifiedRoots: undefined,
      bound,

      acquired: undefined,
    };
  });
