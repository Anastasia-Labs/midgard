import "./availability-challenge-transactions.timeout-output-arithmetic.js";

import { CML, Data } from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import { daAvailabilityCommitmentHash } from "../src/availability-challenge.js";
import {
  DaAvailabilityTransactionError,
  type DaAvailabilityTransactionErrorReason,
  recoverDaAvailabilityCommitmentFromCommitTx,
} from "../src/availability-challenge-transactions.js";
import { encodeCommitteeDaVerifierRedeemer } from "../src/da-verifier.js";
import {
  commitment,
  commitmentHash,
  DAAT_POLICY as DA_VERIFIER_HASH,
  HEADER,
  SCRIPT_ADDRESS,
} from "./availability-challenge-transactions.challenge-record-min-ada.js";

describe("recoverDaAvailabilityCommitmentFromCommitTx", () => {
  const address = CML.Address.from_bech32(SCRIPT_ADDRESS);
  const input = (txHash: string, index: bigint) =>
    CML.TransactionInput.new(CML.TransactionHash.from_hex(txHash), index);
  const plain = () =>
    CML.TransactionOutput.new(address, CML.Value.from_coin(2_000_000n));

  const buildCommitTx = (options: {
    readonly includeWithdrawal?: boolean;
    readonly otherVerifierBefore?: boolean;
    readonly redeemerDataHex?: string;
    readonly withdrawalCoin?: bigint;
  }) => {
    const inputList = CML.TransactionInputList.new();
    inputList.add(input("ab".repeat(32), 0n));
    const outputList = CML.TransactionOutputList.new();
    outputList.add(plain());
    const body = CML.TransactionBody.new(inputList, outputList, 200_000n);
    const withdrawals = CML.MapRewardAccountToCoin.new();
    let rewardIndex = 0n;
    if (options.otherVerifierBefore) {
      const earlier = CML.RewardAddress.new(
        0,
        CML.Credential.new_script(CML.ScriptHash.from_hex("10".repeat(28))),
      );
      withdrawals.insert(earlier, 0n);
      rewardIndex = 1n;
    }
    if (options.includeWithdrawal ?? true) {
      const verifierAddr = CML.RewardAddress.new(
        0,
        CML.Credential.new_script(CML.ScriptHash.from_hex(DA_VERIFIER_HASH)),
      );
      withdrawals.insert(verifierAddr, options.withdrawalCoin ?? 0n);
    }
    if ((options.includeWithdrawal ?? true) || options.otherVerifierBefore) {
      body.set_withdrawals(withdrawals);
    }
    const witnesses = CML.TransactionWitnessSet.new();
    const redeemerHex =
      options.redeemerDataHex ??
      encodeCommitteeDaVerifierRedeemer({
        headerHash: HEADER,
        daCommitmentHex: commitmentHash,
        availabilityCommitment: commitment,
        daParamsRefInputIndex: 0,
        poolRefInputIndex: 1,
        signaturesHex: `00${"aa".repeat(64)}`,
      });
    const legacy = CML.LegacyRedeemerList.new();
    if (options.otherVerifierBefore) {
      legacy.add(
        CML.LegacyRedeemer.new(
          CML.RedeemerTag.Reward,
          0n,
          CML.PlutusData.from_cbor_hex(Data.void()),
          CML.ExUnits.new(1n, 1n),
        ),
      );
    }
    if (options.includeWithdrawal ?? true) {
      legacy.add(
        CML.LegacyRedeemer.new(
          CML.RedeemerTag.Reward,
          rewardIndex,
          CML.PlutusData.from_cbor_hex(redeemerHex),
          CML.ExUnits.new(1n, 1n),
        ),
      );
    }
    if (legacy.len() > 0) {
      witnesses.set_redeemers(CML.Redeemers.new_arr_legacy_redeemer(legacy));
    }
    const t = CML.Transaction.new(body, witnesses, true);
    return {
      cbor: t.to_cbor_hex(),
      hash: CML.hash_transaction(t.body()).to_hex(),
    };
  };

  const rejects = async (
    promise: Promise<unknown>,
    reason: DaAvailabilityTransactionErrorReason,
  ) => {
    const caught = await promise.then(
      () => undefined,
      (cause: unknown) => cause,
    );
    expect(caught).toBeInstanceOf(DaAvailabilityTransactionError);
    expect((caught as DaAvailabilityTransactionError).reason).toBe(reason);
  };

  it("recovers CommitmentV1 from the commit tx da_verifier withdraw-zero redeemer", async () => {
    const commitTx = buildCommitTx({ otherVerifierBefore: true });
    const recovered = await recoverDaAvailabilityCommitmentFromCommitTx({
      commitTxHash: commitTx.hash,
      daVerifierScriptHash: DA_VERIFIER_HASH,
      fetchTransactionCbor: async (hash) =>
        hash === commitTx.hash ? commitTx.cbor : undefined,
      expectedCommitmentHash: commitmentHash,
      expectedHeaderHash: HEADER,
    });
    expect(recovered.commitmentHash).toBe(commitmentHash);
    expect(recovered.headerHash).toBe(HEADER);
    expect(recovered.commitTxHash).toBe(commitTx.hash);
    expect(daAvailabilityCommitmentHash(recovered.commitment)).toBe(
      commitmentHash,
    );
  });

  it("refuses a commitment hash mismatch", async () => {
    const commitTx = buildCommitTx({});
    await rejects(
      recoverDaAvailabilityCommitmentFromCommitTx({
        commitTxHash: commitTx.hash,
        daVerifierScriptHash: DA_VERIFIER_HASH,
        fetchTransactionCbor: async () => commitTx.cbor,
        expectedCommitmentHash: "45".repeat(32),
      }),
      "commitment-hash-mismatch",
    );
  });

  it("refuses a commit tx missing the da_verifier withdrawal or with nonzero coin", async () => {
    const missing = buildCommitTx({ includeWithdrawal: false });
    await rejects(
      recoverDaAvailabilityCommitmentFromCommitTx({
        commitTxHash: missing.hash,
        daVerifierScriptHash: DA_VERIFIER_HASH,
        fetchTransactionCbor: async () => missing.cbor,
      }),
      "apply-commitment-unrecoverable",
    );
    const nonzero = buildCommitTx({ withdrawalCoin: 1n });
    await rejects(
      recoverDaAvailabilityCommitmentFromCommitTx({
        commitTxHash: nonzero.hash,
        daVerifierScriptHash: DA_VERIFIER_HASH,
        fetchTransactionCbor: async () => nonzero.cbor,
      }),
      "apply-commitment-unrecoverable",
    );
  });

  it("refuses fetched bytes that do not hash to the requested commit tx", async () => {
    const commitTx = buildCommitTx({});
    const otherTx = buildCommitTx({ otherVerifierBefore: true });
    await rejects(
      recoverDaAvailabilityCommitmentFromCommitTx({
        commitTxHash: commitTx.hash,
        daVerifierScriptHash: DA_VERIFIER_HASH,
        fetchTransactionCbor: async () => otherTx.cbor,
      }),
      "apply-commitment-unrecoverable",
    );
  });
});
