/**
 * `/submit` over the pending pool: what a submission is answered with, and the
 * bytes the pool and the accept write keep.
 */
import { encodeMidgardProofSubmission } from "@al-ft/midgard-core/cek-proof";
import { computeMidgardNativeTxFullHashFromCanonicalCbor } from "@al-ft/midgard-core/codec";
import { it } from "@effect/vitest";
import { Effect } from "effect";
import { describe, expect } from "vitest";

import { MempoolDB } from "../../src/database/index.js";
import { Globals } from "../../src/services/globals.globals.js";
import { PendingPool } from "../../src/services/pending-pool.js";
import { accept, withoutEffects } from "./acceptance.fixtures.js";
import { isolatedDb } from "./fixtures.environment.js";
import {
  expectSubmitBody,
  makeNativeSubmitTx,
  signedByAnotherKey,
  submitThroughRouter,
  wrapNativeSubmitTx,
} from "./fixtures.submission.js";

export const registerSubmitAcceptanceTests = () => {
  describe("submitting into the pending pool", () => {
    it.effect("keeps a submitted tx's exact bytes in the pool", () =>
      isolatedDb(
        Effect.gen(function* () {
          const pool = yield* PendingPool;
          const proofTx = makeNativeSubmitTx();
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
  });
};
