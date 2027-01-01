import { cardanoTxBytesToMidgardNativeTxCanonicalCbor } from "@al-ft/midgard-core/codec";
import { Deferred, Effect, Fiber, Option } from "effect";
import { describe, expect, it } from "vitest";

import { withSubmitIngressPermit } from "../src/commands/http/submission-capacity.js";
import {
  authorizeAdminRoute,
  decodeSubmitTxCanonicalCbor,
  isAdminRoutePath,
  validateSubmitTxCanonicalCbor,
} from "../src/commands/listen-utils.js";
import { makeCardanoSignedMapOutputTxBytes } from "./helpers/cardano-native-fixtures.js";

const expectUnauthorized = (
  result: ReturnType<typeof authorizeAdminRoute>,
  status: 401 | 403,
) => expect(result).toMatchObject({ authorized: false, status });

describe("listen admin auth helpers", () => {
  it("detects admin route paths", () => {
    for (const path of [
      "/init",
      "/commit",
      "/stateQueue",
      "/logGlobals",
      "/operator/status",
    ]) {
      expect(isAdminRoutePath(path), path).toBe(true);
    }
    for (const path of ["/protocol-info", "/submit"]) {
      expect(isAdminRoutePath(path), path).toBe(false);
    }
  });

  it("requires admin key to be configured", () => {
    expectUnauthorized(authorizeAdminRoute("", undefined), 403);
  });

  it("rejects missing or invalid admin key", () => {
    expectUnauthorized(authorizeAdminRoute("secret", undefined), 401);
    expectUnauthorized(authorizeAdminRoute("secret", "wrong"), 401);
  });

  it("accepts matching admin key", () => {
    const ok = authorizeAdminRoute("secret", "secret");
    expect(ok.authorized).toBe(true);
  });
});

describe("submit admission helpers", () => {
  it("globally bounds concurrent and weighted ingress work and releases every exit", async () => {
    await Effect.runPromise(
      Effect.gen(function* () {
        const entered = yield* Deferred.make<void>();
        const release = yield* Deferred.make<void>();
        const first = yield* Effect.fork(
          withSubmitIngressPermit({
            maxConcurrency: 2,
            maxInFlightBytes: 12_347,
            permitBytes: 8_000,
            effect: Deferred.succeed(entered, undefined).pipe(
              Effect.zipRight(Deferred.await(release)),
              Effect.as("first"),
            ),
          }),
        );
        yield* Deferred.await(entered);

        const deniedByBytes = yield* withSubmitIngressPermit({
          maxConcurrency: 2,
          maxInFlightBytes: 12_347,
          permitBytes: 5_000,
          effect: Effect.succeed("must-not-run"),
        });
        expect(Option.isNone(deniedByBytes)).toBe(true);

        const concurrencyEntered = yield* Deferred.make<void>();
        const concurrencyRelease = yield* Deferred.make<void>();
        const concurrencyHolder = yield* Effect.fork(
          withSubmitIngressPermit({
            maxConcurrency: 1,
            maxInFlightBytes: 12_349,
            permitBytes: 1,
            effect: Deferred.succeed(concurrencyEntered, undefined).pipe(
              Effect.zipRight(Deferred.await(concurrencyRelease)),
            ),
          }),
        );
        yield* Deferred.await(concurrencyEntered);
        const deniedByConcurrency = yield* withSubmitIngressPermit({
          maxConcurrency: 1,
          maxInFlightBytes: 12_349,
          permitBytes: 1,
          effect: Effect.succeed("must-not-run"),
        });
        expect(Option.isNone(deniedByConcurrency)).toBe(true);
        yield* Fiber.interrupt(concurrencyHolder);

        yield* Deferred.succeed(release, undefined);
        expect(Option.getOrUndefined(yield* Fiber.join(first))).toBe("first");

        const failed = yield* Effect.exit(
          withSubmitIngressPermit({
            maxConcurrency: 1,
            maxInFlightBytes: 12_351,
            permitBytes: 12_351,
            effect: Effect.fail("expected"),
          }),
        );
        expect(failed._tag).toBe("Failure");
        const afterFailure = yield* withSubmitIngressPermit({
          maxConcurrency: 1,
          maxInFlightBytes: 12_351,
          permitBytes: 12_351,
          effect: Effect.succeed("released"),
        });
        expect(Option.getOrUndefined(afterFailure)).toBe("released");
      }),
    );
  });

  it("rejects empty and oversized raw canonical tx payloads", () => {
    expect(validateSubmitTxCanonicalCbor(Buffer.alloc(0), 4)).toMatchObject({
      ok: false,
      status: 400,
    });
    expect(validateSubmitTxCanonicalCbor(Buffer.alloc(6), 5)).toMatchObject({
      ok: false,
      status: 413,
    });
  });

  it("accepts valid tx payload and returns byte length", () => {
    expect(validateSubmitTxCanonicalCbor(Buffer.alloc(5), 5)).toMatchObject({
      ok: true,
      byteLength: 5,
    });
  });

  it("rejects ordinary Cardano-signed tx bytes at ingress", () => {
    const cardanoBytes = makeCardanoSignedMapOutputTxBytes();
    expect(decodeSubmitTxCanonicalCbor(cardanoBytes)).toMatchObject({
      ok: false,
      error: "Invalid canonical transaction CBOR payload",
      detail: expect.stringContaining(
        "canonical native transaction decode failed",
      ),
    });
  });

  it("keeps native tx bytes unchanged when payload is already Midgard-native", () => {
    const cardanoBytes = makeCardanoSignedMapOutputTxBytes();
    const nativeBytes =
      cardanoTxBytesToMidgardNativeTxCanonicalCbor(cardanoBytes);
    const decoded = decodeSubmitTxCanonicalCbor(nativeBytes);
    expect(decoded.ok && decoded.submittedTx.txCbor.equals(nativeBytes)).toBe(
      true,
    );
  });

  it("returns an invalid payload result for bytes that are neither native nor convertible Cardano", () => {
    expect(
      decodeSubmitTxCanonicalCbor(Buffer.from("ffff", "hex")),
    ).toMatchObject({
      ok: false,
      error: "Invalid canonical transaction CBOR payload",
    });
  });
});
