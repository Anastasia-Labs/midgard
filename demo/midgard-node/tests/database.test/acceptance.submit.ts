/**
 * `/submit` over the pending pool: what a submission is answered with, and the
 * bytes the pool and the accept write keep.
 */
import { encodeMidgardProofSubmission } from "@al-ft/midgard-core/cek-proof";
import {
  computeMidgardNativeTxFullHashFromCanonicalCbor,
  decodeMidgardNativeTxFullFromCanonicalCbor,
} from "@al-ft/midgard-core/codec";
import { encodeCbor } from "@al-ft/midgard-core/codec/cbor";
import { it } from "@effect/vitest";
import { Effect } from "effect";
import { describe, expect } from "vitest";

import { MempoolDB } from "../../src/database/index.js";
import { NodeConfig } from "../../src/services/config.make-config.js";
import { Globals } from "../../src/services/globals.globals.js";
import { PendingPool } from "../../src/services/pending-pool.js";
import { accept, poolOf, withoutEffects } from "./acceptance.fixtures.js";
import { isolatedDb } from "./fixtures.environment.js";
import {
  expectSubmitBody,
  makeNativeSubmitTx,
  makeReferenceScriptProofSubmitTx,
  signedByAnotherKey,
  submitThroughRouter,
  wrapNativeSubmitTx,
} from "./fixtures.submission.js";

export const registerSubmitAcceptanceTests = () => {
  describe("submitting into the pending pool", () => {
    it.effect(
      "keeps a submitted tx's exact bytes in the pool and refuses other media types",
      () =>
        isolatedDb(
          Effect.gen(function* () {
            const pool = yield* PendingPool;
            const proofTx = makeNativeSubmitTx();
            const rawToProof = yield* submitThroughRouter(
              proofTx.txCanonicalCbor,
              Effect.void,
              { contentType: "application/cbor" },
            );
            expect(rawToProof.status).toBe(415);
            expect(pool.held()).toEqual([]);

            const accepted = yield* submitThroughRouter(
              encodeMidgardProofSubmission({
                transactionCbor: proofTx.txCanonicalCbor,
              }),
              Effect.void,
            );
            expectSubmitBody(accepted, {
              status: 202,
              txIdHex: proofTx.txIdHex,
              duplicate: false,
            });
            expect(
              pool.held().map((tx) => [tx.txId, tx.txCbor, tx.txFullHash]),
            ).toEqual([
              [
                proofTx.txId,
                proofTx.txCanonicalCbor,
                computeMidgardNativeTxFullHashFromCanonicalCbor(
                  proofTx.txCanonicalCbor,
                ),
              ],
            ]);
          }).pipe(Effect.provide(Globals.Default)),
        ),
    );

    it.effect(
      "answers an accepted tx's resubmission as a duplicate and other witnesses as a conflict",
      () =>
        isolatedDb(
          Effect.gen(function* () {
            const pool = yield* PendingPool;
            const attempt = makeNativeSubmitTx(211n);
            const proofEnvelope = wrapNativeSubmitTx(attempt.txCanonicalCbor);
            const admitted = yield* submitThroughRouter(
              proofEnvelope,
              Effect.void,
            );
            expectSubmitBody(admitted, {
              status: 202,
              txIdHex: attempt.txIdHex,
              duplicate: false,
            });

            const taken = pool.take(1, Date.now());
            yield* accept(taken.map(withoutEffects));
            pool.settle(taken, "accepted");
            expect(yield* MempoolDB.retrieveTxCborByHash(attempt.txId)).toEqual(
              attempt.txCanonicalCbor,
            );

            const duplicate = yield* submitThroughRouter(
              proofEnvelope,
              Effect.void,
            );
            expect(duplicate.status).toBe(200);
            expect(duplicate.body).toMatchObject({
              txId: attempt.txIdHex,
              status: "accepted",
              duplicate: true,
            });
            const otherWitnesses = yield* submitThroughRouter(
              wrapNativeSubmitTx(signedByAnotherKey(attempt.txCanonicalCbor)),
              Effect.void,
            );
            expect(otherWitnesses.status).toBe(409);
            expect(otherWitnesses.body).toMatchObject({
              error: "E_TX_ID_BYTES_CONFLICT",
              txId: attempt.txIdHex,
            });
            expect(yield* MempoolDB.retrieveTxCount).toBe(1n);
          }).pipe(Effect.provide(Globals.Default)),
        ),
    );

    it.effect(
      "accepts a reference-input tx with the bytes it was submitted in",
      () =>
        isolatedDb(
          Effect.gen(function* () {
            const pool = yield* PendingPool;
            const attempt = makeReferenceScriptProofSubmitTx(227);
            const admitted = yield* submitThroughRouter(
              attempt.proofEnvelope,
              Effect.void,
            );
            if (admitted.status !== 202) {
              throw new Error(
                `reference-script admission failed: ${JSON.stringify(admitted)}`,
              );
            }
            yield* accept(pool.take(1, Date.now()).map(withoutEffects));

            const stored = yield* MempoolDB.retrieveTxCborByHash(attempt.txId);
            expect(stored).toEqual(attempt.txCanonicalCbor);
            expect(
              decodeMidgardNativeTxFullFromCanonicalCbor(stored).body
                .referenceInputsPreimageCbor,
            ).toEqual(encodeCbor([attempt.referenceOutRef]));
          }).pipe(Effect.provide(Globals.Default)),
        ),
    );

    it.effect(
      "answers new, duplicate and backlog-full submissions over HTTP",
      () =>
        isolatedDb(
          Effect.gen(function* () {
            const testConfig = {
              ...(yield* NodeConfig),
              SUBMIT_INGRESS_MAX_CONCURRENCY: 32,
            };
            const submitTo =
              (pool: ReturnType<typeof poolOf>) => (txCanonicalCbor: Buffer) =>
                submitThroughRouter(
                  wrapNativeSubmitTx(txCanonicalCbor),
                  Effect.void,
                ).pipe(
                  Effect.provideService(PendingPool, pool),
                  Effect.provideService(NodeConfig, testConfig),
                );
            // `/submit` sheds at 80 % of the bound: 3 txs give it 2.
            const submit = submitTo(poolOf(3));

            // Each tx spends its own input: this test is about identity
            // and the bound, not input claims.
            const [firstTx, secondTx, thirdTx] = [101n, 102n, 103n].map(
              (input) => makeNativeSubmitTx(input),
            ) as [
              ReturnType<typeof makeNativeSubmitTx>,
              ReturnType<typeof makeNativeSubmitTx>,
              ReturnType<typeof makeNativeSubmitTx>,
            ];
            const first = yield* submit(firstTx.txCanonicalCbor);
            expectSubmitBody(first, {
              status: 202,
              txIdHex: firstTx.txIdHex,
              duplicate: false,
            });
            const duplicate = yield* submit(firstTx.txCanonicalCbor);
            expectSubmitBody(duplicate, {
              status: 200,
              txIdHex: firstTx.txIdHex,
              duplicate: true,
            });
            expect(duplicate.body.firstSeenAt).toBe(first.body.firstSeenAt);
            expectSubmitBody(yield* submit(secondTx.txCanonicalCbor), {
              status: 202,
              txIdHex: secondTx.txIdHex,
              duplicate: false,
            });

            // The pool is full: a new tx is refused, and a duplicate of a
            // pending one is still answered.
            expect(yield* submit(thirdTx.txCanonicalCbor)).toEqual({
              status: 503,
              body: {
                error: "Submission admission backlog is full",
                backlog: "2",
                maxBacklog: "2",
              },
              retryAfter: "5",
            });
            expectSubmitBody(yield* submit(firstTx.txCanonicalCbor), {
              status: 200,
              txIdHex: firstTx.txIdHex,
              duplicate: true,
            });

            // Identical submissions in parallel: one is new.
            const identicalTx = makeNativeSubmitTx(104n);
            const submitIdentical = submitTo(poolOf(100));
            const identical = yield* Effect.all(
              Array.from({ length: 12 }, () =>
                submitIdentical(identicalTx.txCanonicalCbor),
              ),
              { concurrency: "unbounded" },
            );
            expect(
              identical.filter((result) => result.status === 202),
            ).toHaveLength(1);
            expect(
              identical.filter((result) => result.status === 200),
            ).toHaveLength(11);
            expect(
              identical.every(
                (result) =>
                  result.body.txId === identicalTx.txIdHex &&
                  result.body.status === "queued",
              ),
            ).toBe(true);
          }).pipe(Effect.provide(Globals.Default)),
        ),
    );

    it.effect("caps the pool's bytes across parallel submissions", () =>
      isolatedDb(
        Effect.gen(function* () {
          // Distinct inputs, all encoded in the same number of bytes.
          const attempts = Array.from({ length: 32 }, (_, index) =>
            makeNativeSubmitTx(BigInt(index + 100)),
          );
          const transactionBytes = attempts[0]!.txCanonicalCbor.length;
          expect(
            attempts.every(
              (attempt) => attempt.txCanonicalCbor.length === transactionBytes,
            ),
          ).toBe(true);
          const testConfig = {
            ...(yield* NodeConfig),
            SUBMIT_INGRESS_MAX_CONCURRENCY: 64,
          };
          const submitTo =
            (to: ReturnType<typeof poolOf>) => (txCanonicalCbor: Buffer) =>
              submitThroughRouter(
                wrapNativeSubmitTx(txCanonicalCbor),
                Effect.void,
              ).pipe(
                Effect.provideService(PendingPool, to),
                Effect.provideService(NodeConfig, testConfig),
              );
          // What the pool holds for one of these txs: its bytes and the
          // commit material its check derived.
          const one = poolOf(100);
          yield* submitTo(one)(makeNativeSubmitTx(99n).txCanonicalCbor);
          const heldBytes = one.size().bytes;
          expect(heldBytes).toBeGreaterThan(transactionBytes);
          // `/submit` sheds at 80 % of the byte bound: 5 txs' bytes give
          // it 4.
          const maxBacklogBytes = heldBytes * 4;
          const pool = poolOf(100, heldBytes * 5);
          const submit = submitTo(pool);
          const results = yield* Effect.all(
            attempts.map((attempt) => submit(attempt.txCanonicalCbor)),
            { concurrency: "unbounded" },
          );
          const accepted = results
            .map((result, index) => ({ result, index }))
            .filter(({ result }) => result.status === 202);
          const denied = results.filter((result) => result.status === 503);
          expect(accepted).toHaveLength(4);
          expect(denied).toHaveLength(28);
          expect(
            denied.every(
              ({ body }) =>
                body.error === "Submission admission byte backlog is full" &&
                body.maxBacklogBytes === maxBacklogBytes.toString(),
            ),
          ).toBe(true);
          expect(pool.size()).toEqual({
            txs: 4,
            bytes: maxBacklogBytes,
            queued: 4,
          });

          // A duplicate costs no bytes: it is answered while the pool is
          // full.
          const duplicate = yield* submit(
            attempts[accepted[0]!.index]!.txCanonicalCbor,
          );
          expect(duplicate.status).toBe(200);
          expect(duplicate.body).toMatchObject({ duplicate: true });
        }).pipe(Effect.provide(Globals.Default)),
      ),
    );
  });
};
