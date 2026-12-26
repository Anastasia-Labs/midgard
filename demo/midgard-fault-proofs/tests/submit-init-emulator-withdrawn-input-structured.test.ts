/**
 * Emulator lifecycle tests for `StructuredEvidence` and `InlineEvidence`
 * carriage in `withdrawn-input/step_03` over an oversized (> 16 KB)
 * multi-asset + inline-datum `WithdrawalInfo` leaf.
 */
import { Store, Trie } from "@aiken-lang/merkle-patricia-forestry";
import {
  computeMidgardNativeTxId,
  encodeMidgardNativeTxCompact,
  encodeMidgardSpendInputItem,
} from "@al-ft/midgard-core";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKFraudProof from "@al-ft/midgard-sdk/fraud-proof";
import { Data, type LucidEvolution, type UTxO } from "@lucid-evolution/lucid";
import { Effect } from "effect";
import { describe, expect, it } from "vitest";

import type { ResolvedProverSigner } from "../src/runtime.js";
import {
  nativeTxFromCoreCompact,
  type SubmitStep01TxInclusion,
} from "../src/step-support.js";
import {
  buildWithdrawnInputInit,
  buildWithdrawnInputStep01,
  buildWithdrawnInputStep02,
  buildWithdrawnInputStep03,
  planWithdrawnInputStructuredEvidence,
} from "../src/withdrawn-input/index.js";
import { network } from "./support/emulator/blueprints.js";
import { trieRootHex } from "./support/emulator/catalogue.js";
import {
  alignUnixTimeToEmulatorSlotBoundary,
  expectSingleUtxoWithUnit,
  funderPaymentKeyHash,
} from "./support/emulator/emulator-context.js";
import { makeFaultProofEmulatorHarness } from "./support/emulator/harness.js";
import { makeHeader } from "./support/emulator/header-fixtures.js";
import { captureEmulatorSubmission } from "./support/emulator/measurement.js";
import {
  l2TransactionSourceCbor as l2TransactionSourceCborV1,
  makeNativeTx,
} from "./support/emulator/native-tx.js";
import { publishPlainReferenceScriptUtxo } from "./support/emulator/reference-scripts.publish-operator-lifecycle-reference-scripts.js";
import { submitSetupTx } from "./support/emulator/setup-tx.submit-setup-tx.js";
import { buildAndSubmit, submitTurns } from "./support/submit-steps.js";
import {
  advanceWithdrawnInputToStep03,
  makeWithdrawnInputEmulatorScenario,
} from "./support/withdrawn-input-emulator.js";

const oversizedWithdrawalInfo = (
  outRef: SDK.OutputReference,
): SDK.WithdrawalInfo => {
  const tokenAssets = new Map<string, Map<string, bigint>>(
    Array.from({ length: 100 }, (_, i) => [
      `${i.toString(16).padStart(4, "0")}${"aa".repeat(26)}`,
      new Map([[i.toString(16).padStart(64, "0"), BigInt(i + 1)]]),
    ]),
  );
  const payoutDatumBytes = 12_000;
  return {
    body: {
      l2_outref: outRef,
      l2_owner: "21".repeat(28),
      l2_value: new Map([["", new Map([["", 100_000_000n]])], ...tokenAssets]),
      l1_address: {
        paymentCredential: { PublicKeyCredential: ["41".repeat(28)] },
        stakeCredential: null,
      },
      l1_datum: {
        InlineDatum: {
          data: Array.from(
            { length: Math.ceil(payoutDatumBytes / 64) },
            (_, i) => "aa".repeat(Math.min(64, payoutDatumBytes - i * 64)),
          ),
        },
      },
    },
    signature: ["51".repeat(32), "61".repeat(64)],
    validity: "WithdrawalIsValid",
  };
};

const publishStructuredDatums = async ({
  lucid,
  signer,
  datums,
}: {
  readonly lucid: LucidEvolution;
  readonly signer: ResolvedProverSigner;
  readonly datums: readonly string[];
}): Promise<UTxO[]> => {
  const published: UTxO[] = [];
  for (const datum of datums) {
    signer.selectWallet(lucid);
    const unsigned = await lucid
      .newTx()
      .pay.ToAddressWithData(
        signer.proofMaterialsAddress,
        { kind: "inline", value: datum },
        { lovelace: 100_000_000n },
      )
      .complete({ localUPLCEval: true });
    const signed = await unsigned.sign.withWallet().complete();
    const txHash = await signed.submit();
    await lucid.awaitTx(txHash);
    const utxo = (await lucid.utxosAt(signer.proofMaterialsAddress)).find(
      (candidate) => candidate.txHash === txHash && candidate.datum === datum,
    );
    if (utxo === undefined) {
      throw new Error("published structured evidence datum disappeared");
    }
    published.push(utxo);
  }
  return published;
};

describe("withdrawn-input step-03 StructuredEvidence / InlineEvidence", () => {
  it("convicts via StructuredEvidence on an oversized >16 KB withdrawal and supports InlineEvidence", async () => {
    const harness = await makeFaultProofEmulatorHarness({
      contractOptions: {
        realWithdrawnInput: true,
        alwaysFraudProofCatalogue: true,
      },
    });
    const contracts = harness.contracts.withdrawnInput!;
    const category = harness.catalogue.categories.withdrawnInput!;
    const withdrawnInput: SDK.MidgardTxInput = {
      tx_id: "71".repeat(32),
      output_index: 3n,
    };
    const spendInputCbor = encodeMidgardSpendInputItem({
      txId: Buffer.from(withdrawnInput.tx_id, "hex"),
      outputIndex: Number(withdrawnInput.output_index),
    });
    const tx = makeNativeTx({ spendInputCbors: [spendInputCbor], fee: 7n });
    const txId = computeMidgardNativeTxId(tx).toString("hex");
    const compactCbor = encodeMidgardNativeTxCompact(tx.compact);
    const l2SourceCbor = l2TransactionSourceCborV1(tx);
    const txStore = new Store(undefined);
    await txStore.ready();
    const txTrie = new Trie(txStore);
    await txTrie.insert(
      Buffer.from(txId, "hex"),
      Buffer.from(l2SourceCbor, "hex"),
    );
    const txProof = await txTrie.prove(Buffer.from(txId, "hex"));
    const txPhasRoot = trieRootHex(txTrie);
    const committedTxRoot = await Effect.runPromise(
      SDK.commitCountedRootProgram({
        domain: SDK.ROOT_DOMAINS.transactionsV1,
        phasRoot: txPhasRoot,
        count: 1n,
      }),
    );
    const withdrawalId: SDK.OutputReference = {
      transactionId: "74".repeat(32),
      outputIndex: 0n,
    };
    const withdrawalInfo = oversizedWithdrawalInfo({
      transactionId: withdrawnInput.tx_id,
      outputIndex: withdrawnInput.output_index,
    });
    const withdrawalKey = Buffer.from(
      SDKFraudProof.committedWithdrawalKeyBytes(withdrawalId),
      "hex",
    );
    const withdrawalValue = Buffer.from(
      SDKFraudProof.committedWithdrawalValueBytes(withdrawalInfo),
      "hex",
    );
    const wStore = new Store(undefined);
    await wStore.ready();
    const wTrie = new Trie(wStore);
    await wTrie.insert(withdrawalKey, withdrawalValue);
    const wProof = await wTrie.prove(withdrawalKey);
    const wPhasRoot = trieRootHex(wTrie);
    const committedWithdrawalsRoot = await Effect.runPromise(
      SDK.commitCountedRootProgram({
        domain: SDK.ROOT_DOMAINS.withdrawals,
        phasRoot: wPhasRoot,
        count: 1n,
      }),
    );
    const withdrawalMembership: SDK.WithdrawalSourceMembershipProof = {
      domain: SDK.ROOT_DOMAINS.withdrawals,
      root: committedWithdrawalsRoot,
      phas_root: wPhasRoot,
      count: 1n,
      key: withdrawalId,
      value: withdrawalInfo,
      proof: Data.from(wProof.toCBOR().toString("hex"), SDK.Proof),
    };
    const txInclusion: SubmitStep01TxInclusion = {
      nativeTxId: txId,
      nativeTx: nativeTxFromCoreCompact(tx.compact),
      nativeTxCompactCbor: compactCbor.toString("hex"),
      l2TransactionSourceCbor: l2SourceCbor,
      transactionsPhasRoot: txPhasRoot,
      txMembershipProof: Data.from(txProof.toCBOR().toString("hex"), SDK.Proof),
      txMembershipProofCbor: txProof.toCBOR().toString("hex"),
    };

    const refs: UTxO[] = [];
    for (const [index, step] of contracts.steps.entries()) {
      refs.push(
        (
          await publishPlainReferenceScriptUtxo({
            lucid: harness.proverLucid,
            script: step.spendingScript,
            label: `withdrawn-input structured step 0${(index + 1).toString()}`,
          })
        ).utxo,
      );
    }
    const operatorKeyHash = await funderPaymentKeyHash(harness.funderLucid);
    const startTime =
      alignUnixTimeToEmulatorSlotBoundary(
        harness.funderLucid,
        harness.emulator.now() + 120_000,
      ) - 1;
    const setup = await submitSetupTx({
      lucid: harness.funderLucid,
      contracts: harness.contracts,
      nonceUtxo: harness.nonceUtxo,
      catalogue: harness.catalogue,
      header: makeHeader(
        operatorKeyHash,
        startTime,
        committedTxRoot,
        1n,
        committedWithdrawalsRoot,
        1n,
      ),
    });
    const init = await buildAndSubmit(buildWithdrawnInputInit, {
      lucid: harness.proverLucid,
      blueprint: harness.realBlueprint,
      network,
      contracts,
      category,
      catalogue: {
        policyId: harness.contracts.fraudProofCatalogue.policyId,
        spendingScriptAddress:
          harness.contracts.fraudProofCatalogue.spendingScriptAddress,
        root: harness.catalogue.root,
      },
      signer: harness.proverSigner,
      fraudulentBlockOutRef: setup.fraudulentBlockOutRef,
      witnessReferenceScripts: harness.witnessReferenceScripts,
    });
    const step01 = await buildAndSubmit(buildWithdrawnInputStep01, {
      lucid: harness.proverLucid,
      blueprint: harness.realBlueprint,
      contracts,
      categoryId: category.categoryId,
      network,
      signer: harness.proverSigner,
      threadOutRef: init.nextThreadOutRef,
      stateQueueBlockOutRef: setup.fraudulentBlockOutRef,
      txInclusion,
      referenceScriptUtxo: refs[0]!,
      witnessReferenceScripts: harness.witnessReferenceScripts,
    });
    const step02 = await submitTurns(buildWithdrawnInputStep02, {
      lucid: harness.proverLucid,
      contracts,
      categoryId: category.categoryId,
      signer: harness.proverSigner,
      threadOutRef: step01.nextThreadOutRef,
      evidence: {
        inputs: [withdrawnInput],
        badInputIndex: 0,
        nativeTxCompactCbor: txInclusion.nativeTxCompactCbor,
      },
      referenceScriptUtxo: refs[1]!,
    });

    const planned = planWithdrawnInputStructuredEvidence(withdrawalMembership);
    expect(planned.publicationDatums.length).toBeGreaterThanOrEqual(2);
    const evidenceReferences = await publishStructuredDatums({
      lucid: harness.proverLucid,
      signer: harness.proverSigner,
      datums: planned.publicationDatums,
    });
    const step03Capture = await captureEmulatorSubmission(
      harness.emulator,
      () =>
        buildAndSubmit(buildWithdrawnInputStep03, {
          lucid: harness.proverLucid,
          contracts,
          categoryId: category.categoryId,
          signer: harness.proverSigner,
          threadOutRef: step02.nextThreadOutRef,
          withdrawalMembership,
          evidenceReferences,
          referenceScriptUtxo: refs[2]!,
          witnessReferenceScripts: harness.witnessReferenceScripts,
        }),
    );
    expect(step03Capture.measurement.completeSignedBytes).toBeLessThan(16_384);
    await expectSingleUtxoWithUnit(
      harness.proverLucid,
      step03Capture.result.fraudProofAddress,
      step03Capture.result.fraudProofUnit,
    );

    const inlineScenario = await makeWithdrawnInputEmulatorScenario("fault");
    const { step02: inlineStep02 } =
      await advanceWithdrawnInputToStep03(inlineScenario);
    const inlineFinal = await buildAndSubmit(buildWithdrawnInputStep03, {
      lucid: inlineScenario.harness.proverLucid,
      contracts: inlineScenario.contracts,
      categoryId: inlineScenario.category.categoryId,
      signer: inlineScenario.harness.proverSigner,
      threadOutRef: inlineStep02.nextThreadOutRef,
      withdrawalMembership: inlineScenario.fixture.withdrawalMembership,
      membershipCarriageMode: "inline",
      referenceScriptUtxo: inlineScenario.references[2],
      witnessReferenceScripts: inlineScenario.harness.witnessReferenceScripts,
    });
    await expectSingleUtxoWithUnit(
      inlineScenario.harness.proverLucid,
      inlineFinal.fraudProofAddress,
      inlineFinal.fraudProofUnit,
    );
  }, 600_000);
});
