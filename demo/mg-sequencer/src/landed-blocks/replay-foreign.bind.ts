/**
 * Binding retained copies of foreign blocks against their queue node's
 * `da_commitment`. Any copy imported without commitment verification is held
 * apart (`UnboundCopies`) and never retained or served until verified against
 * the node's commitment; a matching copy is retained, while a mismatch is
 * dropped and a commitment-verified copy fetched in its place. The block's
 * verdict and landed row are not touched: the commitment covers the bytes,
 * not the replay.
 */
import type { OutRef } from "@al-ft/midgard-l1-follower";
import * as SDK from "@al-ft/midgard-sdk/core";
import { Effect, Option } from "effect";

import {
  type ForeignDaBinding,
  type ForeignDaCommitmentAuthority,
  foreignRetainedDaInsert,
  verifyForeignDaCommitmentBinding,
} from "../da/foreign-retained-da.js";
import { DaPayloadsDB } from "../database/index.js";
import type {
  LandedStateQueue,
  LandedStateQueueOutline,
} from "../l1-state-queue/index.js";
import { withFollowerWrite } from "../services/follower-write-gate.js";
import type { FetchDa } from "./replay-foreign.payload.js";
import { retrieveHeads } from "./store.js";

export type ReadNodeDatum = (
  outRef: OutRef,
) => Effect.Effect<SDK.StateQueueNode | null, unknown>;

/** Copies imported unbound, by header hash, until their node binds them. */
export type UnboundCopies = Map<string, DaPayloadsDB.InsertInput>;
const UNBOUND_LIMIT = 1_024;

/** Holds `row` apart; the oldest copy is forgotten past the limit. */
export const keepUnbound = (
  copies: UnboundCopies,
  headerHash: string,
  row: DaPayloadsDB.InsertInput,
) => {
  copies.delete(headerHash);
  copies.set(headerHash, row);
  for (const oldest of copies.keys()) {
    if (copies.size <= UNBOUND_LIMIT) break;
    copies.delete(oldest);
  }
};

/**
 * The pass over the landed queue's nodes. Each foreign node is checked once
 * per availability status per process; a pass that cannot finish a node
 * (no bound body is served yet) logs and leaves it for the next one. It
 * never fails.
 */
export const bindRetainedForeignPayloads = (deps: {
  readonly fetchDa: FetchDa;
  readonly unbound: UnboundCopies;
  readonly authority: ForeignDaBinding["authority"];
  readonly readNodeDatum?: ReadNodeDatum;
}) => {
  const checked = new Set<string>();
  const remember = (key: string) => {
    checked.add(key);
    for (const oldest of checked) {
      if (checked.size <= UNBOUND_LIMIT) break;
      checked.delete(oldest);
    }
  };
  const bindOne = (
    headerHash: string,
    node: SDK.StateQueueNode,
    authority: ForeignDaCommitmentAuthority,
  ) =>
    Effect.gen(function* () {
      const daCommitment = node.da_commitment;
      const availabilityChallenge = node.availability_challenge;
      const binds = (payload: Uint8Array) =>
        verifyForeignDaCommitmentBinding({
          daCommitment,
          availabilityChallenge,
          authority,
          headerHash,
          payload,
        });
      const key = Buffer.from(headerHash, "hex");
      const stored = yield* DaPayloadsDB.retrieveByHeaderHash(key);
      if (
        Option.isSome(stored) &&
        binds(stored.value[DaPayloadsDB.Columns.PAYLOAD_CBOR])
      ) {
        deps.unbound.delete(headerHash);
        return true;
      }
      if (Option.isSome(stored)) {
        yield* Effect.logWarning(
          `dropping the retained DA payload of ${headerHash}: it differs from the attested payload commitment`,
        );
        yield* withFollowerWrite(DaPayloadsDB.removeByHeaderHash(key));
      }
      const held = deps.unbound.get(headerHash);
      deps.unbound.delete(headerHash);
      if (held !== undefined && binds(held.payload_cbor)) {
        yield* withFollowerWrite(DaPayloadsDB.upsertAvailable(held));
        return true;
      }
      const fetched = yield* Effect.either(
        deps.fetchDa(headerHash, node.header, {
          daCommitment,
          availabilityChallenge,
          authority: () => authority,
        }),
      );
      if (fetched._tag === "Left") {
        yield* Effect.logInfo(
          `no bound DA payload of ${headerHash} yet: ${fetched.left.detail}`,
        );
        return false;
      }
      yield* withFollowerWrite(
        DaPayloadsDB.upsertAvailable(
          foreignRetainedDaInsert(
            headerHash,
            node.header,
            node.block_time,
            fetched.right.payloadBytes,
            fetched.right.roots,
            fetched.right.counts,
          ),
        ),
      );
      return true;
    });
  return (queue: LandedStateQueue | LandedStateQueueOutline) =>
    Effect.gen(function* () {
      const foreign = new Set(
        (yield* retrieveHeads)
          .filter((row) => row.kind === "foreign" && row.state === "processed")
          .map((row) => row.headerHash),
      );
      for (const entry of queue.nodes) {
        const { headerHash, daStatus } = entry;
        const key = `${headerHash}/${daStatus ?? ""}`;
        if (checked.has(key) || !foreign.has(headerHash)) continue;
        const node =
          "element" in entry
            ? yield* Effect.either(
                SDK.getStateQueueNodeFromStateQueueDatum(entry.element.datum),
              )
            : deps.readNodeDatum === undefined
              ? undefined
              : yield* Effect.either(
                  deps.readNodeDatum({
                    txHash: entry.txHash,
                    index: entry.outputIndex,
                  }),
                );
        if (
          node === undefined ||
          node._tag === "Left" ||
          node.right === null ||
          node.right.da_commitment.length === 0
        )
          continue;
        const done = yield* bindOne(
          headerHash,
          node.right,
          deps.authority(),
        ).pipe(
          Effect.catchAllCause((cause) =>
            Effect.as(
              Effect.logWarning(
                `binding the retained DA payload of ${headerHash} failed`,
                cause,
              ),
              false,
            ),
          ),
        );
        if (done) remember(key);
      }
    }).pipe(
      Effect.catchAllCause((cause) =>
        Effect.logWarning("the retained DA binding pass failed", cause),
      ),
    );
};
