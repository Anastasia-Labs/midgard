/**
 * One member signs two headers sharing a parent. Only A landed. Check
 * local signature binding, then evaluate the challenge against A with
 * each commitment. A can merge normally or time out if data is withheld.
 * See docs/midgard/decisions/da-sibling-signatures-not-slashable.md.
 */
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import { CML, Data, type UTxO } from "@lucid-evolution/lucid";
import { Effect } from "effect";
import { describe, expect, it } from "vitest";

import {
  advanceToMaturity,
  buildEmptyBlockMerge,
} from "./availability-challenge-pool-slash-lifecycle.build-empty-block-merge.js";
import {
  backingOf,
  expireAndSettle,
  nodeOf,
  snapshot,
  submitBuilt,
  timeoutParams,
} from "./availability-challenge-pool-slash-lifecycle.submit-built.js";
import {
  assertAvailabilityRefusal,
  availabilityDeployment,
  type AvailabilityFixture,
  createAvailabilityFixture,
  openAvailability,
} from "./helpers/availability-challenge-emulator.js";

/** The committee index of the member who signs both siblings. */
const MEMBER = 0;

const signatureHex = (key: CML.PrivateKey, message: Uint8Array) =>
  Buffer.from(key.sign(message).to_raw_bytes()).toString("hex");

const verifies = (key: CML.PrivateKey, message: Uint8Array, hex: string) =>
  key
    .to_public()
    .verify(
      message,
      CML.Ed25519Signature.from_raw_bytes(Buffer.from(hex, "hex")),
    );

/**
 * Sibling B of the fixture's landed block A: the same parent, a different
 * UTxO root and payload, so a different header hash and commitment.
 */
const siblingOf = async (f: AvailabilityFixture) => {
  const header: SDK.StateQueueNode["header"] = {
    ...f.target.stateQueueNode.header,
    utxosRoot: "03".repeat(32),
  };
  const headerHash = await Effect.runPromise(SDK.hashBlockHeader(header));
  const commitment = SDKDa.buildDaAvailabilityCommitment({
    deploymentIdentity: f.contracts.hubOracle.policyId,
    headerHash,
    payload: Uint8Array.of(0xb0),
    responseGeometry: SDKDa.availabilityResponseGeometry({
      chunkByteLength: Number(f.parameters.response_geometry.chunk_byte_length),
      trancheByteLength: Number(
        f.parameters.response_geometry.tranche_byte_length,
      ),
      maxTrancheCount: Number(f.parameters.response_geometry.max_tranche_count),
    }),
  });
  return {
    header,
    headerHash,
    commitment,
    message: SDKDa.daAvailabilityAttestationMessage(
      commitment,
      f.target.stateQueueNode.block_time,
    ),
  };
};

const signedSiblings = async (f: AvailabilityFixture) => {
  const { lucid, contracts } = f;
  const sibling = await siblingOf(f);
  const landedHeader = f.target.stateQueueNode.header;
  expect(sibling.header.prevHeaderHash).toBe(landedHeader.prevHeaderHash);
  expect(sibling.headerHash).not.toBe(f.target.headerHash);

  const member = f.committeeKeys[MEMBER]!;
  const messageA = SDKDa.daAvailabilityAttestationMessage(
    f.commitment,
    f.target.stateQueueNode.block_time,
  );
  const memberOnA = signatureHex(member, messageA);
  const memberOnB = signatureHex(member, sibling.message);
  // Two valid signatures by one member over sibling headers.
  expect(verifies(member, messageA, memberOnA)).toBe(true);
  expect(verifies(member, sibling.message, memberOnB)).toBe(true);
  expect(verifies(member, messageA, memberOnB)).toBe(false);

  const [queue] = await lucid.utxosAtWithUnit(
    contracts.stateQueue.spendingScriptAddress,
    f.queueUnit,
  );
  if (!queue) throw new Error("Missing state-queue node for A");
  expect(nodeOf(queue).da_commitment).toBe(
    SDKDa.daAvailabilityCommitmentHash(f.commitment),
  );
  expect(nodeOf(queue).availability_challenge).toBeNull();
  return { queue, sibling };
};

const siblingQueueNodes = (f: AvailabilityFixture, headerHash: string) =>
  f.lucid.utxosAtWithUnit(
    f.contracts.stateQueue.spendingScriptAddress,
    f.contracts.stateQueue.policyId +
      SDK.STATE_QUEUE_NODE_ASSET_NAME_PREFIX +
      headerHash,
  );

const daParamsNow = async (f: AvailabilityFixture): Promise<UTxO> => {
  const [params] = await f.lucid.utxosAtWithUnit(
    f.contracts.daParamsGovernor.spendingScriptAddress,
    f.contracts.daParamsGovernor.policyId + SDKDa.DA_PARAMS_ASSET_NAME,
  );
  if (!params) throw new Error("Missing DA params");
  return params;
};

describe("a committee member signing sibling headers", () => {
  it("rejects the sibling commitment on the landed node and lets the landed block merge", async () => {
    const f = await createAvailabilityFixture(1);
    const poolBefore = await f.getPool();
    const { queue, sibling } = await signedSiblings(f);

    const open = await openAvailability(f, {
      queue,
      commitment: f.commitment,
    });
    await assertAvailabilityRefusal(
      open.build({ commitment: sibling.commitment }),
      {
        purpose: "withdraw",
        script: "availability-challenge open withdrawal",
        // The Open's only withdrawal.
        index: 0,
      },
      f.scriptNames,
    );
    // Control: the same Open with A's commitment evaluates (not submitted, so
    // A is never challenged here).
    await open.build().complete({ coinSelection: false, localUPLCEval: true });

    // B never entered the queue, so no challenge, timeout or pool Slash can
    // name it.
    expect(await siblingQueueNodes(f, sibling.headerHash)).toHaveLength(0);

    advanceToMaturity(f, queue);
    const merge = await buildEmptyBlockMerge(f, queue);
    await f.submit("merge the landed sibling A", merge.tx);
    expect(
      await f.lucid.utxosAtWithUnit(
        f.contracts.stateQueue.spendingScriptAddress,
        f.queueUnit,
      ),
    ).toHaveLength(0);
    // The pooled bond is untouched, and the member's committee seat is too:
    // the governed DA params are unchanged.
    expect((await f.getPool()).assets).toEqual(poolBefore.assets);
    const params = await daParamsNow(f);
    expect(params.datum).toBe(f.daParamsUtxo.datum);
    expect(
      Data.from(params.datum!, SDKDa.DaParamsDatum).committee.slice(
        MEMBER * 64,
        MEMBER * 64 + 64,
      ),
    ).toBe(
      Buffer.from(f.committeeKeys[MEMBER]!.to_public().to_raw_bytes()).toString(
        "hex",
      ),
    );
  }, 240_000);

  it("still slashes the pool when the landed sibling's data is withheld", async () => {
    const f = await createAvailabilityFixture(1);
    const d = availabilityDeployment(f);
    const { queue, sibling } = await signedSiblings(f);
    await openAvailability(f, { queue, commitment: f.commitment }).then(
      (open) => open.submit(),
    );
    const s = await snapshot(f, d);
    // Nobody publishes A's bytes before the response deadline.
    const terminal = await expireAndSettle(f, d, s);
    const pool = await f.getPool();
    expect(backingOf(pool)).toBeGreaterThanOrEqual(
      f.parameters.da_bond_lovelace,
    );
    const slash = SDKDa.planDaBondPoolSlash({
      poolLovelace: pool.assets.lovelace,
      parameters: f.parameters,
    });
    expect(slash.poolOutputLovelace).toBe(
      pool.assets.lovelace - f.parameters.da_bond_lovelace,
    );
    const built = await Effect.runPromise(
      SDKDa.buildTimeoutDaAvailabilityChallengeTxProgram(
        f.lucid,
        d,
        await timeoutParams(f, s, terminal, pool),
      ),
    );
    await submitBuilt(f, built);
    expect((await f.getPool()).assets.lovelace).toBe(slash.poolOutputLovelace);
    expect((await snapshot(f, d)).queue).toBeUndefined();
    expect(await siblingQueueNodes(f, sibling.headerHash)).toHaveLength(0);
  }, 240_000);
});
