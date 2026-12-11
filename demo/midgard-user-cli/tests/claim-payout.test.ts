import { writeFileSync } from "node:fs";
import { join } from "node:path";

import { WithdrawalValidity } from "@al-ft/midgard-sdk/core";
import { Data } from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import { type ClaimPayoutResult } from "../src/claim-payout.js";
import { type UserNode } from "../src/node.js";
import { setupClaimScene, sumLovelaceAt } from "./claim-payout.fixture.js";
import { SCENE_TIMEOUT_MS } from "./support/user-cli.js";

describe("midgard-user claim-payout (direct 1-tx settlement)", () => {
  it(
    "validates flags, rejects hubOracle mismatch and tampered proofs before signing, supports --dry-run, and settles via --node-endpoint",
    async () => {
      const scene = await setupClaimScene({ reserveCoins: [25_000_000n] });
      const wd = await scene.admitWithdrawal(10_000_000n);
      const finalized = await scene.finalizeBlockOnL1({
        deposits: [],
        withdrawals: [wd],
        endTimeMs: BigInt(wd.inclusionTime) + 10_000n,
      });
      const proof = await finalized.buildWithdrawalProof(wd.eventIdHex);

      // 1. Mutually exclusive offline flags refused
      const both = await scene.runClaim([
        "--withdrawal-event-id",
        wd.eventIdHex,
        ...finalized.daPayloadArgs,
        "--proof-file",
        join(scene.dir, "unused.json"),
      ]);
      expect(both.code).toBe(1);
      expect(both.stderr).toContain("mutually exclusive");

      // 2. Missing proof source refused
      const missingSource = await scene.runClaim([
        "--withdrawal-event-id",
        wd.eventIdHex,
      ]);
      expect(missingSource.code).toBe(1);
      expect(missingSource.stderr).toContain("Provide a proof source");

      // 2b. A DA file is refused without its header, and under a header that
      // does not hash to --header-hash
      const headerless = await scene.runClaim([
        "--withdrawal-event-id",
        wd.eventIdHex,
        ...finalized.daPayloadArgs.slice(0, 2),
      ]);
      expect(headerless.code).toBe(1);
      expect(headerless.stderr).toContain("needs --committed-header");
      const otherHash = await scene.runClaim([
        "--withdrawal-event-id",
        wd.eventIdHex,
        ...finalized.daPayloadArgs.slice(0, 4),
        "--header-hash",
        "ab".repeat(28),
      ]);
      expect(otherHash.code).toBe(1);
      expect(otherHash.stderr).toContain(
        `--committed-header hashes to ${finalized.headerHash}, not --header-hash`,
      );

      // 3. hubOracle mismatch on --node-endpoint refused
      const wrongHubNode: UserNode = {
        hubOraclePolicyId: async () => "ff".repeat(28),
        utxoByOutRef: async () => undefined,
        utxosAt: async () => [],
        txStatus: async () => "not_found",
      };
      const wrongHub = await scene.runClaim(
        [
          "--withdrawal-event-id",
          wd.eventIdHex,
          "--node-endpoint",
          "http://node.local",
        ],
        wrongHubNode,
      );
      expect(wrongHub.code).toBe(1);
      expect(wrongHub.stderr).toContain("does not match deployment manifest");

      // 4. Tampered MPF proof rejected BEFORE signing/submission!
      const recipientBefore = await sumLovelaceAt(
        scene.userLucid,
        scene.recipient.address,
      );
      const tamperedNode: UserNode = {
        hubOraclePolicyId: async () => scene.hubPolicy,
        utxoByOutRef: async () => undefined,
        utxosAt: async () => [],
        txStatus: async () => "not_found",
        withdrawalStatus: async () => ({
          eventId: wd.eventIdHex,
          status: "projected",
          cardanoTxHash: null,
          inclusionTime: null,
          retiredReason: null,
          headerHash: finalized.headerHash,
          withdrawalsRoot: finalized.withdrawalsRoot,
          headLevel: "final",
          withdrawalInfoCbor: wd.infoCbor,
          validity: "WithdrawalIsValid",
          validityCbor: Data.to("WithdrawalIsValid", WithdrawalValidity),
          membership: {
            phasRoot: "ff".repeat(32),
            count: proof.count,
            proofCbor: proof.proofCborHex,
          },
          mmrProof: finalized.mmrProof,
        }),
      };
      const tampered = await scene.runClaim(
        [
          "--withdrawal-event-id",
          wd.eventIdHex,
          "--node-endpoint",
          "http://node.local",
        ],
        tamperedNode,
      );
      expect(tampered.code).toBe(1);
      expect(tampered.stderr).toContain("failed local verification");
      expect(
        await sumLovelaceAt(scene.userLucid, scene.recipient.address),
      ).toBe(recipientBefore);

      // 5. Honest --node-endpoint: --dry-run reports ready_direct_settle, then live run settles in 1 atomic tx!
      const honestNode: UserNode = {
        hubOraclePolicyId: async () => scene.hubPolicy,
        utxoByOutRef: async () => undefined,
        utxosAt: async () => [],
        txStatus: async () => "not_found",
        withdrawalStatus: async () => ({
          eventId: wd.eventIdHex,
          status: "projected",
          cardanoTxHash: null,
          inclusionTime: null,
          retiredReason: null,
          headerHash: finalized.headerHash,
          withdrawalsRoot: finalized.withdrawalsRoot,
          headLevel: "final",
          withdrawalInfoCbor: wd.infoCbor,
          validity: "WithdrawalIsValid",
          validityCbor: Data.to("WithdrawalIsValid", WithdrawalValidity),
          membership: {
            phasRoot: proof.phasRoot,
            count: proof.count,
            proofCbor: proof.proofCborHex,
          },
          mmrProof: finalized.mmrProof,
        }),
      };
      const dryRun = await scene.runClaim(
        [
          "--withdrawal-event-id",
          wd.eventIdHex,
          "--node-endpoint",
          "http://node.local",
          "--dry-run",
        ],
        honestNode,
      );
      expect(dryRun.code).toBe(0);
      const dryJson = JSON.parse(dryRun.stdout) as ClaimPayoutResult;
      expect(dryJson.phase).toBe("ready_direct_settle");
      expect(dryJson.dryRun).toBe(true);
      expect(BigInt(dryJson.deficitAssets.lovelace ?? "0")).toBeGreaterThan(0n);

      const settled = await scene.runClaim(
        [
          "--withdrawal-event-id",
          wd.eventIdHex,
          "--node-endpoint",
          "http://node.local",
        ],
        honestNode,
      );
      expect(settled.stderr).toBe("");
      expect(settled.code).toBe(0);
      const settledJson = JSON.parse(settled.stdout) as ClaimPayoutResult;
      expect(settledJson.phase).toBe("settled");
      expect(settledJson.settleTxHash).toMatch(/^[0-9a-f]{64}$/u);
      expect(settledJson.absorbedDepositTxHashes).toEqual([]);
      expect(settledJson.consolidationTxHashes).toEqual([]);
      scene.emulator.awaitBlock();
      expect(
        await sumLovelaceAt(scene.userLucid, scene.recipient.address),
      ).toBe(recipientBefore + 10_000_000n);

      // Re-running after settlement reports already_settled
      const rerun = await scene.runClaim(
        [
          "--withdrawal-event-id",
          wd.eventIdHex,
          "--node-endpoint",
          "http://node.local",
        ],
        honestNode,
      );
      expect(rerun.code).toBe(0);
      expect((JSON.parse(rerun.stdout) as ClaimPayoutResult).phase).toBe(
        "already_settled",
      );
    },
    SCENE_TIMEOUT_MS,
  );

  it(
    "settles 100% offline via --da-payload-file (auto-absorbing a confirmed deposit when reserve is empty) and via --proof-file",
    async () => {
      // Reserve starts completely EMPTY -> must auto-absorb confirmed deposit first!
      const scene = await setupClaimScene({ reserveCoins: [] });
      const dep = await scene.admitDeposit(20_000_000n);
      const wd1 = await scene.admitWithdrawal(8_000_000n);
      const wd2 = await scene.admitWithdrawal(6_000_000n);
      const maxInclusion = Math.max(
        dep.inclusionTime,
        wd1.inclusionTime,
        wd2.inclusionTime,
      );
      const finalized = await scene.finalizeBlockOnL1({
        deposits: [dep],
        withdrawals: [wd1, wd2],
        endTimeMs: BigInt(maxInclusion) + 10_000n,
      });

      const recipientBefore = await sumLovelaceAt(
        scene.userLucid,
        scene.recipient.address,
      );

      // Dry-run sees needs_reserve_liquidity before deposit absorption
      const dry = await scene.runClaim([
        "--withdrawal-event-id",
        wd1.eventIdHex,
        ...finalized.daPayloadArgs,
        "--dry-run",
      ]);
      expect(dry.code).toBe(0);
      expect((JSON.parse(dry.stdout) as ClaimPayoutResult).phase).toBe(
        "needs_reserve_liquidity",
      );

      // 1. Offline --da-payload-file auto-absorbs dep -> settles wd1 in 1 atomic tx (ZERO mg-node!)
      const res1 = await scene.runClaim([
        "--withdrawal-event-id",
        wd1.eventIdHex,
        ...finalized.daPayloadArgs,
      ]);
      expect(res1.stderr).toBe("");
      expect(res1.code).toBe(0);
      const json1 = JSON.parse(res1.stdout) as ClaimPayoutResult;
      expect(json1.phase).toBe("settled");
      expect(json1.absorbedDepositTxHashes).toHaveLength(1);
      expect(json1.settleTxHash).toMatch(/^[0-9a-f]{64}$/u);
      scene.emulator.awaitSlot(700);
      expect(
        await sumLovelaceAt(scene.userLucid, scene.recipient.address),
      ).toBe(recipientBefore + 8_000_000n);

      // 2. Offline --proof-file settles wd2 from remaining reserve liquidity (ZERO mg-node!)
      const wd2Proof = await finalized.buildWithdrawalProof(wd2.eventIdHex);
      const proofFilePath = join(scene.dir, "wd2-proof.json");
      writeFileSync(
        proofFilePath,
        JSON.stringify({
          headerHash: finalized.headerHash,
          phasRoot: wd2Proof.phasRoot,
          count: wd2Proof.count.toString(),
          proofCbor: wd2Proof.proofCborHex,
          validity: "WithdrawalIsValid",
          mmrProof: {
            ...finalized.mmrProof!,
            pathBits: finalized.mmrProof!.pathBits.toString(),
          },
        }),
      );
      const res2 = await scene.runClaim([
        "--withdrawal-event-id",
        wd2.eventIdHex,
        "--proof-file",
        proofFilePath,
      ]);
      expect(res2.stderr).toBe("");
      expect(res2.code).toBe(0);
      const json2 = JSON.parse(res2.stdout) as ClaimPayoutResult;
      expect(json2.phase).toBe("settled");
      expect(json2.absorbedDepositTxHashes).toEqual([]);
      scene.emulator.awaitBlock();
      expect(
        await sumLovelaceAt(scene.userLucid, scene.recipient.address),
      ).toBe(recipientBefore + 14_000_000n);
    },
    SCENE_TIMEOUT_MS,
  );

  it(
    "auto-consolidates fragmented reserve (>24 UTxOs) before direct settlement and refunds invalid withdrawals",
    async () => {
      // 26 fragmented 2 ADA reserve UTxOs (52 ADA total), deficit ~50 ADA -> needs >24 inputs -> reactive ConsolidateReserve!
      const scene = await setupClaimScene({
        reserveCoins: Array.from({ length: 26 }, () => 2_000_000n),
      });
      const wdValid = await scene.admitWithdrawal(52_000_000n);
      const wdInvalid = await scene.admitWithdrawal(5_000_000n);
      const maxInclusion = Math.max(
        wdValid.inclusionTime,
        wdInvalid.inclusionTime,
      );
      const finalized = await scene.finalizeBlockOnL1({
        deposits: [],
        withdrawals: [
          wdValid,
          { ...wdInvalid, validity: "IncorrectWithdrawalSignature" },
        ],
        endTimeMs: BigInt(maxInclusion) + 10_000n,
      });

      const recipientBefore = await sumLovelaceAt(
        scene.userLucid,
        scene.recipient.address,
      );
      const refundBefore = await sumLovelaceAt(
        scene.userLucid,
        scene.refundTarget.address,
      );

      // 1. Valid withdrawal triggers reactive ConsolidateReserve then settles in 1 tx
      const resValid = await scene.runClaim([
        "--withdrawal-event-id",
        wdValid.eventIdHex,
        ...finalized.daPayloadArgs,
      ]);
      expect(resValid.stderr).toBe("");
      expect(resValid.code).toBe(0);
      const jsonValid = JSON.parse(resValid.stdout) as ClaimPayoutResult;
      expect(jsonValid.phase).toBe("settled");
      expect(jsonValid.consolidationTxHashes.length).toBeGreaterThanOrEqual(1);
      scene.emulator.awaitSlot(700);
      expect(
        await sumLovelaceAt(scene.userLucid, scene.recipient.address),
      ).toBe(recipientBefore + 52_000_000n);

      // 2. Invalid withdrawal takes RefundInvalid path -> returns order ADA to refundTarget!
      const resInvalid = await scene.runClaim([
        "--withdrawal-event-id",
        wdInvalid.eventIdHex,
        ...finalized.daPayloadArgs,
      ]);
      expect(resInvalid.stderr).toBe("");
      expect(resInvalid.code).toBe(0);
      const jsonInvalid = JSON.parse(resInvalid.stdout) as ClaimPayoutResult;
      expect(jsonInvalid.phase).toBe("refunded");
      expect(jsonInvalid.validity).toBe("IncorrectWithdrawalSignature");
      scene.emulator.awaitBlock();
      expect(
        await sumLovelaceAt(scene.userLucid, scene.refundTarget.address),
      ).toBeGreaterThan(refundBefore);
    },
    SCENE_TIMEOUT_MS,
  );
});
