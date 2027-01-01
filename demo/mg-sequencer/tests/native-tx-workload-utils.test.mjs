import assert from "node:assert/strict";

import {
  computeMidgardNativeTxId,
  computeMidgardNativeTxProofCommitment,
  decodeMidgardNativeTxFullFromCanonicalCbor,
  decodeMidgardNativeTxWitnessSetCompact,
  decodeMidgardTxOutput,
  deriveMidgardNativeTxProofSourceFromCanonicalCbor,
  deriveMidgardNativeTxWitnessSetCompact,
  deriveMidgardTxFieldPreimages,
  encodeMidgardNativeTxCanonical,
  encodeMidgardProofSubmission,
  encodeMidgardTxOutput,
  ledgerEd25519SignatureReady,
  verifyMidgardNativeTxProofSource,
  verifyMidgardTxFieldPreimage,
} from "@al-ft/midgard-core";
import { CML } from "@lucid-evolution/lucid";
import { beforeAll, test } from "vitest";

import {
  buildNativeSignedOneToOneWithMinFee,
  buildNativeSignedSplit,
  decodeCoin,
  outputHasMultiAssets,
  toOutRefCbor,
} from "../scripts/native-tx-workload-utils.mjs";
import { checkSubmissionBody } from "../src/commands/http/submission-check.ts";

beforeAll(() => ledgerEd25519SignatureReady());

const makeSignerFixture = (lovelace = 10_000_000n) => {
  const signer = CML.PrivateKey.generate_ed25519();
  const keyHash = signer.to_public().hash();
  const address = Buffer.from(
    CML.EnterpriseAddress.new(0, CML.Credential.new_pub_key(keyHash))
      .to_address()
      .to_raw_bytes(),
  );
  const spendOutRefCbor = toOutRefCbor(Buffer.alloc(32, 0x11), 0);
  const lovelaceOutputCbor = encodeMidgardTxOutput({
    address,
    value: { lovelace, assets: new Map() },
  });
  return { signer, address, spendOutRefCbor, lovelaceOutputCbor };
};

const SUBMISSION_CHECK_CONFIG = {
  maxSubmitTxCborBytes: 16_384,
  rules: {
    expectedNetworkId: 0n,
    minFeeA: 1n,
    minFeeB: 2_000n,
    slotConfig: { zeroTime: 0, zeroSlot: 0, slotLength: 1_000 },
  },
};

test("workload producer emits strict canonical V1 fields and passes V1 admission checks", () => {
  const { signer, spendOutRefCbor, lovelaceOutputCbor } = makeSignerFixture();
  const produced = buildNativeSignedOneToOneWithMinFee({
    spendOutRefCbor,
    inputOutputCbor: lovelaceOutputCbor,
    signer,
    minFeeA: SUBMISSION_CHECK_CONFIG.rules.minFeeA,
    minFeeB: SUBMISSION_CHECK_CONFIG.rules.minFeeB,
  });
  const canonicalCbor = Buffer.from(produced.txHex, "hex");
  const transaction = decodeMidgardNativeTxFullFromCanonicalCbor(canonicalCbor);
  const source =
    deriveMidgardNativeTxProofSourceFromCanonicalCbor(canonicalCbor);
  const fields = deriveMidgardTxFieldPreimages(canonicalCbor);
  const transactionCommitment = computeMidgardNativeTxProofCommitment(source);

  assert.deepEqual(encodeMidgardNativeTxCanonical(transaction), canonicalCbor);
  assert.deepEqual(computeMidgardNativeTxId(transaction), produced.txId);
  assert.deepEqual(
    verifyMidgardNativeTxProofSource({
      transactionId: produced.txId,
      source,
    }),
    transaction.compact,
  );
  assert.equal(fields[6]?.fieldName, "script_witnesses");
  assert.equal(fields[7]?.fieldName, "address_witnesses");
  assert.deepEqual(
    fields[6]?.preimageCbor,
    transaction.witnessSet.scriptTxWitsPreimageCbor,
  );
  assert.deepEqual(
    fields[7]?.preimageCbor,
    transaction.witnessSet.addrTxWitsPreimageCbor,
  );
  assert.deepEqual(
    decodeMidgardNativeTxWitnessSetCompact(source.witnessSetCompactCbor),
    deriveMidgardNativeTxWitnessSetCompact(transaction.witnessSet),
  );

  for (const [fieldIndex, substitutedPreimage] of [
    [6, fields[7].preimageCbor],
    [7, fields[6].preimageCbor],
  ]) {
    assert.throws(() =>
      verifyMidgardTxFieldPreimage({
        transactionId: produced.txId,
        transactionCommitment,
        source,
        fieldIndex,
        preimageCbor: substitutedPreimage,
      }),
    );
  }

  const envelope = encodeMidgardProofSubmission({
    transactionCbor: canonicalCbor,
  });
  const checked = checkSubmissionBody(
    envelope,
    SUBMISSION_CHECK_CONFIG,
    1_000_000,
  );
  assert.equal(checked.ok, true);
  assert.equal(checked.normalized.txIdHex, produced.txId.toString("hex"));
  assert.equal(decodeCoin(produced.outputCbor), 10_000_000n - produced.fee);
});

test("builders preserve multi-assets, handle CBOR fee-size boundaries, and emit admitted splits and chains", () => {
  const { signer, address, spendOutRefCbor, lovelaceOutputCbor } =
    makeSignerFixture();
  const policyHex = "aa".repeat(28);
  const multiAssetOutput = encodeMidgardTxOutput({
    address,
    value: {
      lovelace: 5_000_000n,
      assets: new Map([[policyHex, new Map([["746f6b656e", 42n]])]]),
    },
  });

  assert.equal(decodeCoin(lovelaceOutputCbor.toString("hex")), 10_000_000n);
  assert.equal(decodeCoin(lovelaceOutputCbor), 10_000_000n);
  assert.equal(outputHasMultiAssets(lovelaceOutputCbor), false);
  assert.equal(outputHasMultiAssets(multiAssetOutput), true);

  // One-to-one min-fee builder preserves multi-assets on the output.
  const multiAssetTx = buildNativeSignedOneToOneWithMinFee({
    spendOutRefCbor,
    inputOutputCbor: multiAssetOutput,
    signer,
    minFeeA: SUBMISSION_CHECK_CONFIG.rules.minFeeA,
    minFeeB: SUBMISSION_CHECK_CONFIG.rules.minFeeB,
  });
  const revalued = decodeMidgardTxOutput(multiAssetTx.outputCbor);
  assert.equal(revalued.value.lovelace, 5_000_000n - multiAssetTx.fee);
  assert.equal(revalued.value.assets.get(policyHex)?.get("746f6b656e"), 42n);
  assert.equal(
    checkSubmissionBody(
      encodeMidgardProofSubmission({
        transactionCbor: Buffer.from(multiAssetTx.txHex, "hex"),
      }),
      SUBMISSION_CHECK_CONFIG,
      1_000_000,
    ).ok,
    true,
  );

  // Input right across the CBOR uint16/uint32 boundary (65,536 lovelace) must
  // converge with requiredFee <= fee instead of oscillating indefinitely.
  const boundaryInput = encodeMidgardTxOutput({
    address,
    value: { lovelace: 67_851n, assets: new Map() },
  });
  const boundaryTx = buildNativeSignedOneToOneWithMinFee({
    spendOutRefCbor,
    inputOutputCbor: boundaryInput,
    signer,
    minFeeA: SUBMISSION_CHECK_CONFIG.rules.minFeeA,
    minFeeB: SUBMISSION_CHECK_CONFIG.rules.minFeeB,
  });
  assert.equal(
    checkSubmissionBody(
      encodeMidgardProofSubmission({
        transactionCbor: Buffer.from(boundaryTx.txHex, "hex"),
      }),
      SUBMISSION_CHECK_CONFIG,
      1_000_000,
    ).ok,
    true,
  );

  // Split rejects multi-asset sources and emits lovelace-only outputs that chain cleanly.
  assert.throws(
    () =>
      buildNativeSignedSplit({
        spendOutRefCbor,
        inputOutputCbor: multiAssetOutput,
        signer,
        outputCount: 2,
        minFeeA: SUBMISSION_CHECK_CONFIG.rules.minFeeA,
        minFeeB: SUBMISSION_CHECK_CONFIG.rules.minFeeB,
      }),
    /lovelace-only/,
  );

  const split = buildNativeSignedSplit({
    spendOutRefCbor,
    inputOutputCbor: lovelaceOutputCbor,
    signer,
    outputCount: 3,
    minFeeA: SUBMISSION_CHECK_CONFIG.rules.minFeeA,
    minFeeB: SUBMISSION_CHECK_CONFIG.rules.minFeeB,
  });
  assert.equal(split.outputs.length, 3);
  for (const output of split.outputs) {
    assert.equal(outputHasMultiAssets(output.outputCbor), false);
  }
  const totalOut = split.outputs.reduce(
    (sum, output) => sum + decodeCoin(output.outputCbor),
    0n,
  );
  assert.equal(totalOut + split.fee, 10_000_000n);

  const checkedSplit = checkSubmissionBody(
    encodeMidgardProofSubmission({
      transactionCbor: Buffer.from(split.txHex, "hex"),
    }),
    SUBMISSION_CHECK_CONFIG,
    1_000_000,
  );
  assert.equal(checkedSplit.ok, true);
  assert.equal(checkedSplit.normalized.txIdHex, split.txId.toString("hex"));

  const chained = buildNativeSignedOneToOneWithMinFee({
    spendOutRefCbor: split.outputs[0].spendOutRefCbor,
    inputOutputCbor: split.outputs[0].outputCbor,
    signer,
    minFeeA: SUBMISSION_CHECK_CONFIG.rules.minFeeA,
    minFeeB: SUBMISSION_CHECK_CONFIG.rules.minFeeB,
  });
  const checkedChained = checkSubmissionBody(
    encodeMidgardProofSubmission({
      transactionCbor: Buffer.from(chained.txHex, "hex"),
    }),
    SUBMISSION_CHECK_CONFIG,
    1_000_000,
  );
  assert.equal(checkedChained.ok, true);
});
