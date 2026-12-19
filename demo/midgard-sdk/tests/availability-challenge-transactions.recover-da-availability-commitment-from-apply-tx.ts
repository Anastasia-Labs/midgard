import "./availability-challenge-transactions.timeout-output-arithmetic.js";

import { CML, Data } from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import {
  buildDaAvailabilityCommitment,
  daAvailabilityCommitmentHash,
} from "../src/availability-challenge.js";
import {
  DaAvailabilityTransactionError,
  type DaAvailabilityTransactionErrorReason,
  recoverDaAvailabilityCommitmentFromCommitTx,
} from "../src/availability-challenge-transactions.js";
import {
  CommitteeContinuation,
  DaVerifierRedeemer,
} from "../src/da-commit-proof.js";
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

  const siblings = ["33", "44", "55"].map((byte) =>
    buildDaAvailabilityCommitment({
      deploymentIdentity: commitment.deployment_identity,
      headerHash: byte.repeat(28),
      payload: Uint8Array.of(42),
      responseGeometry: commitment.response_geometry,
    }),
  );

  const proof = (
    child: typeof commitment,
    headerHash = child.header_hash,
    daCommitmentHex = daAvailabilityCommitmentHash(child),
  ) =>
    Data.from(
      encodeCommitteeDaVerifierRedeemer({
        headerHash,
        daCommitmentHex,
        availabilityCommitment: child,
        daParamsRefInputIndex: 0,
        poolRefInputIndex: 1,
        signaturesHex: `00${"aa".repeat(64)}`,
      }),
    );

  const continuation = (child: typeof commitment) =>
    Data.castTo(
      {
        header_hash: child.header_hash,
        da_commitment: daAvailabilityCommitmentHash(child),
        proof: Data.castTo(
          {
            payload_byte_length: child.payload_byte_length,
            tranche_descriptors: child.tranche_descriptors,
            signatures: `00${"aa".repeat(64)}`,
          },
          CommitteeContinuation,
        ),
      },
      DaVerifierRedeemer,
    );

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
    const redeemerHex = options.redeemerDataHex ?? Data.to([proof(commitment)]);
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

  const recover = (
    tx: ReturnType<typeof buildCommitTx>,
    headerHash = HEADER,
    expectedCommitmentHash = commitmentHash,
  ) =>
    recoverDaAvailabilityCommitmentFromCommitTx({
      commitTxHash: tx.hash,
      daVerifierScriptHash: DA_VERIFIER_HASH,
      fetchTransactionCbor: async (hash) =>
        hash === tx.hash ? tx.cbor : undefined,
      expectedHeaderHash: headerHash,
      expectedCommitmentHash,
    });

  it.each([
    { children: [commitment] },
    { children: [...siblings, commitment] },
  ])(
    "recovers every child of a $children.length-node append by header and commitment hash",
    async ({ children }) => {
      const tx = buildCommitTx({
        otherVerifierBefore: true,
        redeemerDataHex: Data.to(
          children.map((child, index) =>
            index === 0 ? proof(child) : continuation(child),
          ),
        ),
      });
      for (const child of children) {
        const hash = daAvailabilityCommitmentHash(child);
        expect(await recover(tx, child.header_hash, hash)).toEqual({
          commitment: child,
          commitmentHash: hash,
          headerHash: child.header_hash,
          commitTxHash: tx.hash,
        });
      }
    },
  );

  it("refuses a sibling's commitment hash for the requested header", async () => {
    const sibling = siblings[0]!;
    const tx = buildCommitTx({
      redeemerDataHex: Data.to([proof(sibling), continuation(commitment)]),
    });
    await rejects(
      recover(tx, HEADER, daAvailabilityCommitmentHash(sibling)),
      "commitment-hash-mismatch",
    );
  });

  it("refuses an entry whose advertised hash differs from its preimage", async () => {
    const tx = buildCommitTx({
      redeemerDataHex: Data.to([proof(commitment, HEADER, "45".repeat(32))]),
    });
    await rejects(recover(tx), "commitment-hash-mismatch");
  });

  it.each([
    ["a missing header", Data.to([proof(siblings[0]!)])],
    ["a duplicate header", Data.to([proof(commitment), proof(commitment)])],
    ["a swapped commitment preimage", Data.to([proof(siblings[0]!, HEADER)])],
    ["a single unwrapped proof", Data.to(proof(commitment))],
  ])("refuses %s", async (_, redeemerDataHex) => {
    await rejects(
      recover(buildCommitTx({ redeemerDataHex })),
      "apply-commitment-unrecoverable",
    );
  });

  it("refuses a commit tx missing the da_verifier withdrawal or with nonzero coin", async () => {
    const missing = buildCommitTx({ includeWithdrawal: false });
    await rejects(recover(missing), "apply-commitment-unrecoverable");
    const nonzero = buildCommitTx({ withdrawalCoin: 1n });
    await rejects(recover(nonzero), "apply-commitment-unrecoverable");
  });

  it("refuses fetched bytes that do not hash to the requested commit tx", async () => {
    const commitTx = buildCommitTx({});
    const otherTx = buildCommitTx({ otherVerifierBefore: true });
    await rejects(
      recover({ hash: commitTx.hash, cbor: otherTx.cbor }),
      "apply-commitment-unrecoverable",
    );
  });
});
