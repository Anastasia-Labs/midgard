import type { FraudProofRawL1Transaction } from "@al-ft/midgard-fault-proofs/workflow/raw-l1-snapshot";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import { CML, credentialToAddress, Data } from "@lucid-evolution/lucid";
import { describe, expect, it, vi } from "vitest";

import { recoverWatcherAttestedCommitment } from "../../src/availability/commitment-source.js";

const HEADER = "22".repeat(28);
const QUEUE_POLICY = "55".repeat(28);
const DA_VERIFIER_HASH = "66".repeat(28);
const NODE_NAME = SDK.STATE_QUEUE_NODE_ASSET_NAME_PREFIX + HEADER;
const GEOMETRY = SDKDa.availabilityResponseGeometry(
  SDKDa.DA_AVAILABILITY_RESPONSE_GEOMETRY_MEASUREMENT_CANDIDATE,
);
const makeCommitment = (headerHash: string) =>
  SDKDa.buildDaAvailabilityCommitment({
    deploymentIdentity: "11".repeat(28),
    headerHash,
    payload: Uint8Array.from({ length: 4_000 }, (_, i) => (i * 17 + 3) % 256),
    responseGeometry: GEOMETRY,
  });
const commitment = makeCommitment(HEADER);
const children = [
  ...Array.from({ length: 19 }, (_, i) =>
    makeCommitment(i.toString(16).padStart(2, "0").repeat(28)),
  ),
  commitment,
];
const commitmentHash = SDKDa.daAvailabilityCommitmentHash(commitment);
const address = CML.Address.from_bech32(
  credentialToAddress("Preprod", { type: "Script", hash: "77".repeat(28) }),
);

const plain = () =>
  CML.TransactionOutput.new(address, CML.Value.from_coin(2_000_000n));

const makeCommitTx = (inputTxHash: string): FraudProofRawL1Transaction => {
  const inputList = CML.TransactionInputList.new();
  inputList.add(
    CML.TransactionInput.new(CML.TransactionHash.from_hex(inputTxHash), 0n),
  );
  const outputList = CML.TransactionOutputList.new();
  const mint = CML.Mint.new();
  const proofs = children.map((child, index) => {
    outputList.add(plain());
    mint.set(
      CML.ScriptHash.from_hex(QUEUE_POLICY),
      CML.AssetName.from_hex(
        SDK.STATE_QUEUE_NODE_ASSET_NAME_PREFIX + child.header_hash,
      ),
      1n,
    );
    if (index > 0)
      return Data.castTo(
        {
          header_hash: child.header_hash,
          da_commitment: SDKDa.daAvailabilityCommitmentHash(child),
          proof: Data.castTo(
            {
              payload_byte_length: child.payload_byte_length,
              tranche_descriptors: child.tranche_descriptors,
              signatures: "",
            },
            SDK.CommitteeContinuation,
          ),
        },
        SDK.DaVerifierRedeemer,
      );
    return Data.from(
      SDKDa.encodeCommitteeDaVerifierRedeemer({
        headerHash: child.header_hash,
        daCommitmentHex: SDKDa.daAvailabilityCommitmentHash(child),
        availabilityCommitment: child,
        daParamsRefInputIndex: 0,
        poolRefInputIndex: 1,
        signaturesHex: "",
      }),
    );
  });
  const body = CML.TransactionBody.new(inputList, outputList, 200_000n);
  body.set_mint(mint);
  const withdrawals = CML.MapRewardAccountToCoin.new();
  withdrawals.insert(
    CML.RewardAddress.new(
      0,
      CML.Credential.new_script(CML.ScriptHash.from_hex(DA_VERIFIER_HASH)),
    ),
    0n,
  );
  body.set_withdrawals(withdrawals);

  const redeemers = CML.MapRedeemerKeyToRedeemerVal.new();
  redeemers.insert(
    CML.RedeemerKey.new(CML.RedeemerTag.Reward, 0n),
    CML.RedeemerVal.new(
      CML.PlutusData.from_cbor_hex(Data.to(proofs)),
      CML.ExUnits.new(100_000n, 100_000_000n),
    ),
  );
  const witnessSet = CML.TransactionWitnessSet.new();
  witnessSet.set_redeemers(
    CML.Redeemers.new_map_redeemer_key_to_redeemer_val(redeemers),
  );
  return {
    txHash: CML.hash_transaction(body).to_hex(),
    bodyCbor: body.to_cbor_hex(),
    witnessSetCbor: witnessSet.to_cbor_hex(),
    redeemersCbor: null,
    isValid: true,
    inclusionPoint: {} as FraudProofRawL1Transaction["inclusionPoint"],
    confirmationDepth: 30,
    resolvedInputs: [],
    resolvedReferenceInputs: [],
  };
};

const scenario = (commits = 1) => {
  const commitTxs = Array.from({ length: commits }, (_, index) =>
    makeCommitTx(`${index.toString(16).padStart(2, "0")}`.repeat(32)),
  );
  const readHistory = vi.fn(async (_unit: string) => commitTxs);
  return { commitTxs, readHistory };
};

const recover = (
  s: ReturnType<typeof scenario>,
  expectedCommitmentHash: string,
) =>
  recoverWatcherAttestedCommitment({
    headerHash: HEADER,
    expectedCommitmentHash,
    stateQueuePolicyId: QUEUE_POLICY,
    daVerifierScriptHash: DA_VERIFIER_HASH,
    readHistory: s.readHistory,
  });

const refusal = async (promise: Promise<unknown>) => {
  const caught = await promise.then(
    () => undefined,
    (cause: unknown) => cause,
  );
  expect(caught).toBeInstanceOf(SDKDa.DaAvailabilityTransactionError);
  return (caught as SDKDa.DaAvailabilityTransactionError).reason;
};

describe("watcher committee commitment recovery", () => {
  it("recovers the twentieth child's commitment from the shared mint transaction", async () => {
    const s = scenario();
    const recovered = await recover(s, commitmentHash);
    expect(s.readHistory).toHaveBeenCalledWith(QUEUE_POLICY + NODE_NAME);
    expect(recovered.headerHash).toBe(HEADER);
    expect(recovered.commitmentHash).toBe(commitmentHash);
    expect(recovered.commitTxHash).toBe(s.commitTxs[0]!.txHash);
    expect(SDKDa.daAvailabilityCommitmentHash(recovered.commitment)).toBe(
      commitmentHash,
    );
  });

  it("refuses a commitment that does not hash to the node's da_commitment", async () => {
    await expect(refusal(recover(scenario(), "99".repeat(32)))).resolves.toBe(
      "commitment-hash-mismatch",
    );
  });

  it.each([0, 2])(
    "refuses a history with %i canonical CommitBlockHeader transactions",
    async (commits) => {
      await expect(
        refusal(recover(scenario(commits), commitmentHash)),
      ).resolves.toBe("apply-commitment-unrecoverable");
    },
  );
});
