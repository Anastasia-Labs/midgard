import {
  aikenSerialisedPlutusDataCborPreservingMapOrder,
  replacePlutusConstrFieldCbor,
} from "@al-ft/midgard-core/plutus-data-cbor";
import { Constr, Data } from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import {
  prepareFabricatedEventArm1Carriage,
  splitFabricatedEventRawBytesIntoChunkDatums,
} from "../src/fabricated-event-arm1-carriage.js";
import { prepareFabricatedDepositFromCommittedLeaves } from "../src/prepare-fabricated-deposit.prepare-fabricated-deposit-from-committed-leaves.js";
import { prepareFabricatedWithdrawalFromCommittedLeaves } from "../src/prepare-fabricated-withdrawal.prepare-fabricated-withdrawal-from-committed-leaves.js";
import {
  canUseFabricatedDepositStep01InlineArm,
  deriveFabricatedDepositStep01CarriedHandoff,
  parseSubmitFabricatedDepositInclusion,
} from "../src/submit-fabricated-deposit-step-01.derive-fabricated-deposit-step01-handoff.js";
import {
  canUseFabricatedWithdrawalStep01InlineArm,
  deriveFabricatedWithdrawalStep01CarriedHandoff,
  parseSubmitFabricatedWithdrawalInclusion,
} from "../src/submit-fabricated-withdrawal-step-01.derive-fabricated-withdrawal-step01-handoff.js";
import {
  AUTHENTIC_INCLUSION_TIME as DEP_INCLUSION_TIME,
  buildDepositsBlockFixture,
  HASH_AUTHENTIC_DEPOSIT_INFO,
  HEADER_END_TIME,
  HEADER_START_TIME,
  KEY_AUTHENTIC_DEPOSIT_ID,
} from "./fabricated-deposit.build-deposits-block-fixture.js";
import { presentEventWitness as depPresentWitness } from "./fabricated-deposit.fabricated-deposit-evidence-admission.js";
import {
  AUTHENTIC_INCLUSION_TIME as WDR_INCLUSION_TIME,
  buildWithdrawalsBlockFixture,
  HASH_AUTHENTIC_WITHDRAWAL_CONTENT,
  KEY_AUTHENTIC_WITHDRAWAL_ID,
  VALUE_AUTHENTIC_WITHDRAWAL_INFO,
} from "./fabricated-withdrawal.build-withdrawals-block-fixture.js";
import { presentEventWitness as wdrPresentWitness } from "./fabricated-withdrawal.fabricated-withdrawal-evidence-admission.js";
import { h28 } from "./helpers/canonical-block-evidence-fixture.js";
import { syntheticUtxo } from "./helpers/fabricated-event-fixture.js";

describe("fabricated_deposit & fabricated_withdrawal Arm 1 preparation and handoff", () => {
  it("classifies an oversized 16,385 B deposit leaf with '' sentinel and derives Arm 1 handoff", async () => {
    const oversizedValue = "de".repeat(16_385);
    const fixture = await buildDepositsBlockFixture({
      leaves: [{ key: KEY_AUTHENTIC_DEPOSIT_ID, value: oversizedValue }],
    });
    const plan = await prepareFabricatedDepositFromCommittedLeaves({
      headerHash: fixture.headerHash,
      committedDepositsRoot: fixture.depositsRoot,
      depositCount: fixture.depositCount,
      headerStartTime: HEADER_START_TIME,
      headerEndTime: HEADER_END_TIME,
      entries: fixture.entries,
      witness: depPresentWitness(),
    });
    expect(plan.challengedLeaf.committedDepositInfo).toBeNull();
    expect(plan.challengedLeaf.committedDepositInfoHash).toBe("");
    expect(plan.challengedLeaf.requiresCarriedStep01).toBe(true);
    expect(plan.classification.fault).toEqual({
      MismatchedDepositContent: {
        committed_deposit_info_hash: "",
        authentic_deposit_info_hash: HASH_AUTHENTIC_DEPOSIT_INFO,
        event_inclusion_time: DEP_INCLUSION_TIME,
      },
    });
    expect(canUseFabricatedDepositStep01InlineArm(oversizedValue)).toBe(false);

    const inclusion = parseSubmitFabricatedDepositInclusion(
      plan.depositInclusion,
    );
    const handoff = await deriveFabricatedDepositStep01CarriedHandoff({
      stateQueuePolicyId: h28(0x15),
      header: fixture.header,
      blockTime: fixture.header.endTime,
      headerHash: fixture.headerHash,
      inclusion,
      valueCarriageMode: "ref_chunks",
    });
    expect(handoff.step02State.committed_deposit_info_hash).toBe("");

    // Chunk splitting + carriage verification matches 5 x <= 4,000 B chunks.
    const chunkDatums =
      splitFabricatedEventRawBytesIntoChunkDatums(oversizedValue);
    expect(chunkDatums).toHaveLength(5);
    const chunkUtxos = chunkDatums.map((datum, idx) =>
      syntheticUtxo({
        txIdByte: 0x61 + idx,
        outputIndex: idx,
        datum,
        assets: { lovelace: 2_000_000n },
      }),
    );
    const carriage = prepareFabricatedEventArm1Carriage({
      rawLeafHex: oversizedValue,
      keyCbor: inclusion.committedDepositIdCbor,
      phasRoot: inclusion.depositsPhasRoot,
      membershipProof: inclusion.depositMembershipProof,
      valueCarriage: { mode: "ref_chunks", chunkUtxos },
      network: "Preview",
      baseReferenceInputs: [],
      label: "fabricated-deposit arm1 test",
    });
    expect(carriage.referenceInputs).toHaveLength(5);
    expect(carriage.excludedUtxos).toHaveLength(5);

    // Tampered chunk fails closed before building tx.
    expect(() =>
      prepareFabricatedEventArm1Carriage({
        rawLeafHex: oversizedValue,
        keyCbor: inclusion.committedDepositIdCbor,
        phasRoot: inclusion.depositsPhasRoot,
        membershipProof: inclusion.depositMembershipProof,
        valueCarriage: { mode: "ref_chunks", chunkUtxos: chunkUtxos.slice(1) },
        network: "Preview",
        baseReferenceInputs: [],
        label: "fabricated-deposit arm1 mismatch",
      }),
    ).toThrow(/do not concatenate/u);
  });

  it("detects tampered WithdrawalValidity shapes even when (body, signature) matches authentic L1 order", async () => {
    const tamperedValidityLeaf =
      aikenSerialisedPlutusDataCborPreservingMapOrder(
        replacePlutusConstrFieldCbor(
          VALUE_AUTHENTIC_WITHDRAWAL_INFO,
          [2],
          Data.to(new Constr(8, [])),
        ),
      );
    const tamperedSpentLenLeaf =
      aikenSerialisedPlutusDataCborPreservingMapOrder(
        replacePlutusConstrFieldCbor(
          VALUE_AUTHENTIC_WITHDRAWAL_INFO,
          [2],
          Data.to(new Constr(2, ["aa".repeat(31)])),
        ),
      );
    for (const tamperedLeaf of [tamperedValidityLeaf, tamperedSpentLenLeaf]) {
      const fixture = await buildWithdrawalsBlockFixture({
        leaves: [{ key: KEY_AUTHENTIC_WITHDRAWAL_ID, value: tamperedLeaf }],
      });
      const plan = await prepareFabricatedWithdrawalFromCommittedLeaves({
        headerHash: fixture.headerHash,
        committedWithdrawalsRoot: fixture.withdrawalsRoot,
        withdrawalCount: fixture.withdrawalCount,
        headerStartTime: HEADER_START_TIME,
        headerEndTime: HEADER_END_TIME,
        entries: fixture.entries,
        witness: wdrPresentWitness(),
      });
      expect(plan.challengedLeaf.committedWithdrawalInfo).toBeNull();
      expect(plan.challengedLeaf.committedWithdrawalContentHash).toBe("");
      expect(plan.challengedLeaf.requiresCarriedStep01).toBe(true);
      expect(plan.classification.fault).toEqual({
        MismatchedWithdrawalContent: {
          committed_withdrawal_content_hash: "",
          authentic_withdrawal_content_hash: HASH_AUTHENTIC_WITHDRAWAL_CONTENT,
          event_inclusion_time: WDR_INCLUSION_TIME,
        },
      });
      expect(canUseFabricatedWithdrawalStep01InlineArm(tamperedLeaf)).toBe(
        false,
      );

      const inclusion = parseSubmitFabricatedWithdrawalInclusion(
        plan.withdrawalInclusion,
      );
      for (const mode of ["inline_bytes", "ref_inline_data"] as const) {
        const handoff = await deriveFabricatedWithdrawalStep01CarriedHandoff({
          stateQueuePolicyId: h28(0x15),
          header: fixture.header,
          blockTime: fixture.header.endTime,
          headerHash: fixture.headerHash,
          inclusion,
          valueCarriageMode: mode,
        });
        expect(handoff.step02State.committed_withdrawal_content_hash).toBe("");
      }
    }
  });

  it("classifies an oversized 16,385 B withdrawal leaf with '' sentinel and validates RefInlineData carriage", async () => {
    const oversizedValue = "fa".repeat(16_385);
    const fixture = await buildWithdrawalsBlockFixture({
      leaves: [{ key: KEY_AUTHENTIC_WITHDRAWAL_ID, value: oversizedValue }],
    });
    const plan = await prepareFabricatedWithdrawalFromCommittedLeaves({
      headerHash: fixture.headerHash,
      committedWithdrawalsRoot: fixture.withdrawalsRoot,
      withdrawalCount: fixture.withdrawalCount,
      headerStartTime: HEADER_START_TIME,
      headerEndTime: HEADER_END_TIME,
      entries: fixture.entries,
      witness: wdrPresentWitness(),
    });
    expect(plan.challengedLeaf.committedWithdrawalContentHash).toBe("");
    expect(plan.challengedLeaf.requiresCarriedStep01).toBe(true);

    // RefInlineData validates exact serialiseData match on canonical WithdrawalInfo.
    const dataUtxo = syntheticUtxo({
      txIdByte: 0x71,
      outputIndex: 0,
      datum: VALUE_AUTHENTIC_WITHDRAWAL_INFO,
      assets: { lovelace: 2_000_000n },
    });
    const inlineFixture = await buildWithdrawalsBlockFixture({
      leaves: [
        {
          key: KEY_AUTHENTIC_WITHDRAWAL_ID,
          value: VALUE_AUTHENTIC_WITHDRAWAL_INFO,
        },
      ],
    });
    const carriage = prepareFabricatedEventArm1Carriage({
      rawLeafHex: VALUE_AUTHENTIC_WITHDRAWAL_INFO,
      keyCbor: KEY_AUTHENTIC_WITHDRAWAL_ID,
      phasRoot: inlineFixture.withdrawalsPhasRoot,
      membershipProof: [],
      valueCarriage: { mode: "ref_inline_data", dataUtxo },
      network: "Preview",
      baseReferenceInputs: [],
      label: "fabricated-withdrawal ref_inline_data test",
    });
    expect(carriage.referenceInputs).toEqual([dataUtxo]);
  });
});
