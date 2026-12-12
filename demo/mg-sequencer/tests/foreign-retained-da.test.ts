import * as SDK from "@al-ft/midgard-sdk/core";
import { daBlockEnvelope } from "@al-ft/midgard-sdk/test-support/da-block-bytes";
import { Clock, Effect } from "effect";
import { afterEach, expect, it, vi } from "vitest";

import {
  fetchForeignRetainedDa,
  FOREIGN_DA_RETRY_BASE_MS,
  foreignDaFetchMemo,
} from "../src/da/foreign-retained-da.js";
import { Globals } from "../src/services/globals.globals.js";
import { ContractDeploymentIdentity } from "../src/services/midgard-contracts.make-midgard-contract-runtime.js";
import { normalFixture } from "./foreign-block-import.normal-fixture.js";
import {
  type ForeignBlock,
  rehash,
  withBuiltValidationTracePair,
} from "./helpers/foreign-block.js";
import {
  attested,
  AVAILABILITY,
} from "./landed-blocks-replay-foreign.availability.js";
import { serveBytes } from "./landed-blocks-replay-foreign.transport.js";

const identity = ContractDeploymentIdentity.make({
  kind: "manifest",
  hubOraclePolicyId: AVAILABILITY.deploymentIdentity,
});
/** The binding of `payload`'s queue node: every committed node carries one. */
const bindingOf = async (payload: ForeignBlock) => ({
  ...(await attested(payload)),
  authority: () => AVAILABILITY,
});
const acquire = async (
  payload: ForeignBlock,
  deployment = AVAILABILITY.deploymentIdentity,
) =>
  Effect.runPromise(
    Effect.either(
      fetchForeignRetainedDa(payload.headerHash, payload.header, {
        binding: await bindingOf(payload),
      }),
    ).pipe(
      Effect.provide(Globals.Default),
      Effect.provideService(
        ContractDeploymentIdentity,
        ContractDeploymentIdentity.make({
          kind: "manifest",
          hubOraclePolicyId: deployment,
        }),
      ),
    ),
  );

const transport = (material: (index: number) => Buffer | undefined) =>
  serveBytes(async (index) => material(index), 2);
afterEach(() => vi.restoreAllMocks());

it("acquires canonical-header-bound bytes from a configured committee without an optional retrieval role", async () => {
  const payload = await normalFixture();
  const bytes = payload.bytes;
  const t = transport(() => bytes);
  const result = await acquire(payload);
  expect(result._tag).toBe("Right");
  if (result._tag === "Right") expect(result.right.payloadBytes).toEqual(bytes);
  expect(t.requests).toEqual([0]);
});

it("accepts an honest block with a transaction whose header pins the validation-trace pair to the empty tree", async () => {
  const payload = await normalFixture();
  expect(payload.header.validationTracesRoot).toBe(SDK.EMPTY_MERKLE_TREE_ROOT);
  expect(payload.header.validationTraceCount).toBe(0n);
  expect(payload.view.transactions).toHaveLength(1);
  const bytes = payload.bytes;
  transport(() => bytes);
  const result = await acquire(payload);
  if (result._tag === "Left") throw result.left;
  expect(result.right.payloadBytes).toEqual(bytes);
});

it("refuses a peer block whose header commits its built validation-trace pair", async () => {
  const payload = await withBuiltValidationTracePair(await normalFixture());
  const bytes = payload.bytes;
  const t = transport(() => bytes);
  const result = await acquire(payload);
  expect(result._tag).toBe("Left");
  expect(t.requests).toEqual([0]);
});

it("refuses a self-consistent peer envelope whose body differs from canonical commitments", async () => {
  const payload = await normalFixture();
  const substituted = (await rehash({ ...payload.block, transactions: [] }))
    .bytes;
  const canonical = payload.bytes;
  const t = transport((index) => (index === 0 ? substituted : canonical));
  const result = await acquire(payload);
  expect(result._tag).toBe("Right");
  if (result._tag === "Right")
    expect(result.right.payloadBytes).toEqual(canonical);
  expect(t.requests).toEqual([0, 1]);
});

it("returns typed missing when every configured public source is unavailable", async () => {
  const payload = await normalFixture();
  const t = transport(() => undefined);
  const result = await acquire(payload);
  expect(result._tag).toBe("Left");
  if (result._tag === "Left")
    expect(result.left).toMatchObject({
      reason: "missing",
      foreignHeaderHash: payload.headerHash,
    });
  expect(t.requests).toEqual([0, 1]);
});

it("refuses a commitment authority from another deployment before opening transport", async () => {
  const payload = await normalFixture();
  const bytes = payload.bytes;
  const t = transport(() => bytes);
  const result = await acquire(payload, "ff".repeat(28));
  expect(result._tag).toBe("Left");
  if (result._tag === "Left")
    expect(result.left).toMatchObject({ reason: "missing" });
  expect(t.get).not.toHaveBeenCalled();
});

/** A clock that reads `time.ms`, so the memo is driven without sleeping. */
const time = { ms: 0 };
const fixedClock: Clock.Clock = {
  [Clock.ClockTypeId]: Clock.ClockTypeId,
  unsafeCurrentTimeMillis: () => time.ms,
  currentTimeMillis: Effect.sync(() => time.ms),
  unsafeCurrentTimeNanos: () => BigInt(time.ms) * 1_000_000n,
  currentTimeNanos: Effect.sync(() => BigInt(time.ms) * 1_000_000n),
  sleep: () => Effect.void,
};

it("backs off a header whose fetch failed, asking no peer before its next attempt, and forgets it once fetched", async () => {
  const payload = await normalFixture();
  const bytes = payload.bytes;
  let serve = false;
  const t = transport(() => (serve ? bytes : undefined));
  const fetchDa = foreignDaFetchMemo();
  const binding = await bindingOf(payload);
  const fetch = () =>
    Effect.runPromise(
      Effect.either(fetchDa(payload.headerHash, payload.header, binding)).pipe(
        Effect.provide(Globals.Default),
        Effect.provideService(ContractDeploymentIdentity, identity),
        Effect.withClock(fixedClock),
      ),
    );
  time.ms = 1_000_000;
  expect((await fetch())._tag).toBe("Left");
  expect(t.requests).toEqual([0, 1]);
  // Within the first backoff: missing at once, no peer asked.
  time.ms += FOREIGN_DA_RETRY_BASE_MS - 1;
  const early = await fetch();
  expect(early._tag).toBe("Left");
  if (early._tag === "Left")
    expect(early.left).toMatchObject({
      reason: "missing",
      detail: expect.stringContaining("backs off 1 ms after 1 failed attempts"),
    });
  expect(t.requests).toEqual([0, 1]);
  // Due: asked again; a second failure doubles the wait.
  time.ms += 1;
  expect((await fetch())._tag).toBe("Left");
  expect(t.requests).toEqual([0, 1, 0, 1]);
  time.ms += 2 * FOREIGN_DA_RETRY_BASE_MS - 1;
  expect((await fetch())._tag).toBe("Left");
  expect(t.requests).toHaveLength(4);
  // Due again, and served: fetched, and the header is forgotten.
  time.ms += 1;
  serve = true;
  expect((await fetch())._tag).toBe("Right");
  expect(t.requests).toHaveLength(5);
  expect((await fetch())._tag).toBe("Right");
  expect(t.requests).toHaveLength(6);
});

it("asks the next peer within the fetch when a body differs from the attested commitment", async () => {
  const payload = await normalFixture();
  // The same body recompressed: other bytes under the same header.
  const variant = await daBlockEnvelope(payload.block, { mode: "zstd" });
  const canonical = payload.bytes;
  const t = transport((index) => (index === 0 ? variant : canonical));
  const result = await Effect.runPromise(
    Effect.either(
      fetchForeignRetainedDa(payload.headerHash, payload.header, {
        binding: await bindingOf(payload),
      }),
    ).pipe(
      Effect.provide(Globals.Default),
      Effect.provideService(ContractDeploymentIdentity, identity),
    ),
  );
  if (result._tag === "Left") throw result.left;
  expect(result.right).toMatchObject({ bound: true });
  expect(result.right.payloadBytes).toEqual(canonical);
  expect(t.requests).toEqual([0, 1]);
});
