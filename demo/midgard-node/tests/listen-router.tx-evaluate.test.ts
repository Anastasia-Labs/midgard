import { encodeMidgardProofSubmission } from "@al-ft/midgard-core/cek-proof";
import { MIDGARD_CONSENSUS_LIMITS } from "@al-ft/midgard-core/consensus-profile";
import { NAMED_NETWORK_L1_SLOT_CONFIGS } from "@al-ft/midgard-core/l1-slot-config";
import {
  evaluateMidgardCekVerdict,
  evaluateMidgardTxRedeemers,
  type MidgardCekVerdictRequest,
} from "@al-ft/midgard-validation/phase-b";
import { HttpServerRequest, HttpServerResponse } from "@effect/platform";
import { Deferred, Effect, Fiber } from "effect";
import { describe, expect, it } from "vitest";

import { makeEvaluateDraft } from "../../midgard-validation/tests/phase-b.evaluate-tx-redeemers.fixture.js";
import {
  makePostTxEvaluateHandler,
  postTxEvaluateHandler,
} from "../src/commands/http/evaluate.js";
import { NodeConfig } from "../src/services/config.make-config.js";
import { Lucid } from "../src/services/lucid.js";
import {
  MempoolLedgerCache,
  type MempoolLedgerCacheService,
} from "../src/services/mempool-ledger-cache.mempool-ledger-cache-service.js";
import { makeTestNodeConfig } from "./helpers/test-node-config.js";

const SLOT_CONFIG = NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod;

const envelope = (draft: ReturnType<typeof makeEvaluateDraft>) =>
  encodeMidgardProofSubmission({
    transactionCbor: draft.candidate.submission.txCbor,
  });

const post = (
  draft: ReturnType<typeof makeEvaluateDraft>,
  handler = postTxEvaluateHandler,
  contentType = "application/vnd.midgard.v1+cbor",
) =>
  Effect.gen(function* () {
    const body = envelope(draft);
    const response = yield* handler.pipe(
      Effect.provideService(
        HttpServerRequest.HttpServerRequest,
        HttpServerRequest.fromWeb(
          new Request("http://midgard.test/tx/evaluate", {
            method: "POST",
            headers: {
              "content-type": contentType,
              "content-length": body.length.toString(),
            },
            body: new Uint8Array(body),
          }),
        ),
      ),
      Effect.provideService(MempoolLedgerCache, {
        withPhaseBLock: (effect) => effect,
        currentState: Effect.succeed(new Map(draft.state)),
      } as Partial<MempoolLedgerCacheService> as MempoolLedgerCacheService),
      Effect.provideService(
        NodeConfig,
        makeTestNodeConfig({ NETWORK: "Preprod" }),
      ),
      Effect.provideService(Lucid, {
        api: { config: () => ({ slotConfig: SLOT_CONFIG }) },
      } as never),
    );
    const web = HttpServerResponse.toWeb(response);
    return {
      status: web.status,
      retryAfter: web.headers.get("retry-after"),
      body: (yield* Effect.promise(() => web.json())) as Record<
        string,
        unknown
      >,
    };
  });

describe("POST /tx/evaluate", () => {
  it("refuses with 503 when maxConcurrency is 0 without evaluating the draft", async () => {
    let invoked = false;
    const handler = makePostTxEvaluateHandler({
      maxConcurrency: 0,
      evaluateCekVerdict: () => {
        invoked = true;
        return Effect.die("must not run");
      },
    });
    const response = await Effect.runPromise(
      post(makeEvaluateDraft([0n, 0n]), handler),
    );
    expect(response.status).toBe(503);
    expect(response.retryAfter).toBe("5");
    expect(invoked).toBe(false);
  });

  it("returns the per-redeemer budgets the evaluator computes", async () => {
    const draft = makeEvaluateDraft([0n, 0n]);
    const expected = await Effect.runPromise(
      evaluateMidgardTxRedeemers({
        txCbor: draft.candidate.submission.txCbor,
        readState: () => Effect.succeed(draft.state),
        expectedNetworkId: 0n,
        limits: MIDGARD_CONSENSUS_LIMITS,
        config: { l1SlotConfig: SLOT_CONFIG },
      }),
    );
    if (expected.kind !== "evaluated") throw new Error(expected.detail);
    const [budget] = expected.redeemers;
    const response = await Effect.runPromise(post(draft));
    expect(response).toEqual({
      status: 200,
      retryAfter: null,
      body: {
        redeemers: [
          {
            tag: 0,
            index: "0",
            memory: budget!.memory.toString(),
            steps: budget!.steps.toString(),
          },
        ],
      },
    });
  });

  it("answers 422 for a failing script", async () => {
    const response = await Effect.runPromise(
      post(makeEvaluateDraft([0n, 0n], true)),
    );
    expect(response.status).toBe(422);
    expect(response.body.error).toBe("E_TX_EVALUATION_FAILED");
  });

  it("answers 415 for another media type", async () => {
    const response = await Effect.runPromise(
      post(
        makeEvaluateDraft([0n, 0n]),
        postTxEvaluateHandler,
        "application/json",
      ),
    );
    expect(response.status).toBe(415);
  });

  it("refuses with Retry-After when its concurrency share is busy", async () => {
    await Effect.runPromise(
      Effect.gen(function* () {
        const entered = yield* Deferred.make<void>();
        const release = yield* Deferred.make<void>();
        const handler = makePostTxEvaluateHandler({
          maxConcurrency: 1,
          evaluateCekVerdict: (request: MidgardCekVerdictRequest) =>
            Deferred.succeed(entered, undefined).pipe(
              Effect.zipRight(Deferred.await(release)),
              Effect.zipRight(
                Effect.sync(() => evaluateMidgardCekVerdict(request)),
              ),
            ),
        });
        const draft = makeEvaluateDraft([0n, 0n]);
        const first = yield* Effect.fork(post(draft, handler));
        yield* Deferred.await(entered);
        const busy = yield* post(draft, handler);
        expect(busy.status).toBe(503);
        expect(busy.retryAfter).toBe("5");
        yield* Deferred.succeed(release, undefined);
        const done = yield* Fiber.join(first);
        expect(done.status).toBe(200);
        const again = yield* post(draft, handler);
        expect(again.status).toBe(200);
      }),
    );
  });

  it("answers 503 when the evaluator returns indeterminate or fails", async () => {
    const indeterminateHandler = makePostTxEvaluateHandler({
      maxConcurrency: 1,
      evaluateCekVerdict: () =>
        Effect.succeed({ kind: "indeterminate", detail: "native pool error" }),
    });
    const indeterminateResp = await Effect.runPromise(
      post(makeEvaluateDraft([0n, 0n]), indeterminateHandler),
    );
    expect(indeterminateResp.status).toBe(503);
    expect(indeterminateResp.retryAfter).toBe("5");

    const failingHandler = makePostTxEvaluateHandler({
      maxConcurrency: 1,
      evaluateCekVerdict: () => Effect.fail(new Error("evaluator crashed")),
    });
    const failingResp = await Effect.runPromise(
      post(makeEvaluateDraft([0n, 0n]), failingHandler),
    );
    expect(failingResp.status).toBe(503);
    expect(failingResp.retryAfter).toBe("5");
  });
});
