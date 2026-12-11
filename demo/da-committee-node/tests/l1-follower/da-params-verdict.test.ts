import type { FollowStatus, OutRef } from "@al-ft/midgard-l1-follower";
import {
  type SimOutput,
  simUniverse,
} from "@al-ft/midgard-l1-follower/testing";
import * as SDK from "@al-ft/midgard-sdk/da";
import { credentialToAddress, Data } from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import { followerDaAttestationReader } from "../../src/l1/da-attestation-reader.js";
import { DaParamsCheck } from "../../src/l1/da-params-verdict.js";
import { openLandingChain } from "./landing-chain.js";

const POLICY = "55".repeat(28);

const CONFIGURED = {
  committeeHex: "01".repeat(32) + "02".repeat(32),
  committeeSignersHash: "0c".repeat(32),
  threshold: 2,
};

/** A DA parameters output at the simulator's tracked address. */
const paramsOutput = (differ: Partial<typeof CONFIGURED> = {}): SimOutput => {
  const params = { ...CONFIGURED, ...differ };
  const datum: SDK.DaParamsDatum = {
    committee: params.committeeHex,
    committee_signers_hash: params.committeeSignersHash,
    da_threshold: BigInt(params.threshold),
    owners: ["22".repeat(28), "33".repeat(28)],
    update_threshold: 2n,
  };
  return {
    address: simUniverse().trackedAddress,
    lovelace: 5_000_000n,
    assets: new Map([[POLICY, new Map([[SDK.DA_PARAMS_ASSET_NAME, 1n]])]]),
    datum: Buffer.from(
      Data.to(datum as never, SDK.DaParamsDatum as never),
      "hex",
    ),
  };
};

const openChecked = async () => {
  const member = await openLandingChain();
  const reader = followerDaAttestationReader(member.store(), {
    daParamsGovernorPolicyId: POLICY,
    // The simulator's tracked address: `0x70` and its script hash.
    daParamsGovernorAddress: credentialToAddress("Preprod", {
      type: "Script",
      hash: "5a".repeat(28),
    }),
  });
  const calls = { reads: 0, matches: 0 };
  const check = new DaParamsCheck(
    {
      fetchDaParams: () => {
        calls.reads += 1;
        return reader.fetchDaParams();
      },
    },
    member.store(),
    CONFIGURED,
    () => {
      calls.matches += 1;
    },
  );
  /** The follower's status at its cursor, as the loop publishes it. */
  const status = async (): Promise<Pick<FollowStatus, "cursor">> => {
    const cursor = await member.store().cursor();
    return {
      cursor:
        cursor === null
          ? null
          : {
              slot: cursor.point.slot,
              height: cursor.height,
              generation: cursor.generation,
            },
    };
  };
  return { member, check, calls, status };
};

describe("the DA parameters verdict", () => {
  it("reads on follower progress, says why it differs, and calls back on each turn to a match", async () => {
    const { member, check, calls, status } = await openChecked();
    expect(check.current()).toEqual({ kind: "unread", reason: "not read yet" });
    expect(await check.observe({ cursor: null })).toEqual({
      kind: "unread",
      reason: "not read yet",
    });
    expect(calls.reads).toBe(0);

    expect(await check.observe(await status())).toEqual({
      kind: "unread",
      reason: "expected exactly one DA params UTxO, found 0",
    });
    expect(await check.observe(await status())).toMatchObject({
      kind: "unread",
    });
    expect(calls.reads).toBe(1);

    // Each change spends the output before it and creates the next.
    let previous: OutRef | null = null;
    const change = async (output: SimOutput) => {
      const landed = await member.forwardTxs([
        {
          inputs: [
            member.chain.outsideInput(),
            ...(previous === null ? [] : [previous]),
          ],
          outputs: [output],
          nonce: member.chain.nonce(),
        },
      ]);
      previous = { txHash: landed.txHashes[0]!, index: 0 };
      return check.observe(await status());
    };

    expect(
      await change(paramsOutput({ committeeHex: "03".repeat(64) })),
    ).toEqual({
      kind: "mismatch",
      reason: "on-chain DA committee does not match committee node config",
    });
    expect(
      await change(paramsOutput({ committeeSignersHash: "0d".repeat(32) })),
    ).toEqual({
      kind: "mismatch",
      reason:
        "on-chain DA committee_signers_hash does not match committee node config",
    });
    expect(await change(paramsOutput({ threshold: 3 }))).toEqual({
      kind: "mismatch",
      reason: "on-chain DA threshold does not match committee node config",
    });
    const beforeMatch = previous;
    expect(calls).toEqual({ reads: 4, matches: 0 });

    expect(await change(paramsOutput())).toEqual({ kind: "match" });
    expect(calls).toEqual({ reads: 5, matches: 1 });

    // Progress that leaves the output live reads nothing.
    await member.forward([]);
    expect(await check.observe(await status())).toEqual({ kind: "match" });
    expect(calls).toEqual({ reads: 5, matches: 1 });

    // The same parameters in a new output: read again, still a match.
    expect(await change(paramsOutput())).toEqual({ kind: "match" });
    expect(calls).toEqual({ reads: 6, matches: 1 });

    // The rollback takes both matching outputs away: the threshold stands again.
    await member.rollBack(3);
    expect(await check.observe(await status())).toEqual({
      kind: "mismatch",
      reason: "on-chain DA threshold does not match committee node config",
    });
    expect(calls).toEqual({ reads: 7, matches: 1 });

    previous = beforeMatch;
    expect(await change(paramsOutput())).toEqual({ kind: "match" });
    expect(calls).toEqual({ reads: 8, matches: 2 });
  });
});
