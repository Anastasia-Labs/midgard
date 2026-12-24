import { Store, Trie } from "@aiken-lang/merkle-patricia-forestry";
import {
  computeMidgardNativeTxId,
  encodeMidgardNativeTxCanonical,
  encodeMidgardNativeTxCompact,
  encodeMidgardSpendInputItem,
  encodeMidgardTxOutput,
  ledgerEd25519SignatureReady,
} from "@al-ft/midgard-core";
import * as SDK from "@al-ft/midgard-sdk/core";
import { acceptedVerdictSubject } from "@al-ft/midgard-sdk/fraud-proof";
import { Data } from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import type { Ledger } from "../src/ledger-store/index.js";
import {
  resolveSpendInputDescriptor,
  spendInputSignerFindings,
  spendInputSignerReplayEvent,
  spendSignerFromAddress,
} from "../src/spend-input-signer-missing/spend-input-signer-missing.js";
import { buildSpendInputSignerMissingStep01Accepted } from "../src/spend-input-signer-missing/submit-step-01-accepted.js";
import { buildSpendInputSignerMissingStep01PreState } from "../src/spend-input-signer-missing/submit-step-01-pre-state.js";
import { buildSpendInputSignerMissingStep02 } from "../src/spend-input-signer-missing/submit-step-02.js";
import { completeCanonicalReplayPredecessorStoreLedger } from "../src/workflow/complete-replay.admit-complete-canonical-replay-predecessor.js";
import { block, OTHER, SPENT } from "./helpers/event-ledger-committed-steps.js";
import {
  commitForcedBlock,
  eventPreState,
  publishReferences,
} from "./spend-input-signer-missing-lifecycle.commit-forced-block.js";
import { familyDriver } from "./spend-input-signer-missing-lifecycle.family-driver.js";
import {
  ed25519Keypair,
  garbageWitness,
  network,
  prepareSpendInputSignerMissingEvidence,
  priorLedgerFor,
  registeredContracts,
  signedNativeTx,
  witnessSetCompactHex,
} from "./spend-input-signer-missing-lifecycle.registered-contracts.js";
import { registerChunkedVerifyRewardAccount } from "./support/emulator/emulator-context.js";
import { makeFaultProofEmulatorHarness } from "./support/emulator/harness.js";
import { makeNativeTx } from "./support/emulator/native-tx.js";
import { buildDecodingBlockFixture } from "./support/native-script-decoding-emulator.build-decoding-block-fixture.js";
import {
  EMULATOR_HEADER_CLOCK_HEADROOM_MS,
  emulatorSuccessorHeaderStart,
  setupFraudulentBlock,
  submitSuccessorBlockTx,
} from "./support/submit-init-emulator-fixtures.js";
import {
  buildAndSubmit,
  publishProofChunks,
  submitTurns,
} from "./support/submit-steps.js";

/** Pub-key enterprise output with an undecodable native `script_ref`. */
const undecodableNativePubKeyOutput = (
  paymentCredentialHex: string,
): Buffer => {
  const base = encodeMidgardTxOutput({
    address: Buffer.concat([
      Buffer.from([0x60]),
      Buffer.from(paymentCredentialHex, "hex"),
    ]),
    value: { lovelace: 2_000_000n, assets: new Map() },
  });
  return Buffer.concat([
    Buffer.from("a3", "hex"),
    base.subarray(1),
    Buffer.from("03", "hex"),
    Buffer.from("8200428109", "hex"),
  ]);
};

describe("spendInputSignerMissing Wave-2 unit tests", () => {
  it("resolves pub-key signer from descriptor.address even when output carries undecodable native script_ref", async () => {
    await ledgerEd25519SignatureReady();
    const owner = ed25519Keypair(0x31);
    const priorTxId = "44".repeat(32);
    const outRefBytes = encodeMidgardSpendInputItem({
      txId: Buffer.from(priorTxId, "hex"),
      outputIndex: 0,
    });
    const output = undecodableNativePubKeyOutput(owner.keyHash);
    const resolvedDesc = resolveSpendInputDescriptor({
      outRef: outRefBytes,
      output,
      label: "test-undecodable-native",
    });
    expect(resolvedDesc).toBeDefined();
    const scan = spendSignerFromAddress(
      resolvedDesc!.descriptor.address,
      "55".repeat(32),
      [],
    );
    expect(scan?.paymentCredentialHex).toBe(owner.keyHash);
    expect(scan?.signerPresent).toBe(false);

    const store = new Store(undefined);
    await store.ready();
    const trie = new Trie(store);
    await trie.insert(outRefBytes, resolvedDesc!.descriptorCbor);
    const proof = await trie.prove(outRefBytes);
    const priorRoot = Buffer.from(trie.hash).toString("hex");
    const tx = signedNativeTx({
      outRefBytes,
      fee: 10n,
      witnesses: () => [garbageWitness(0)],
    });
    const txId = computeMidgardNativeTxId(tx).toString("hex");
    const evidence = prepareSpendInputSignerMissingEvidence({
      subject: acceptedVerdictSubject(txId),
      inputIndex: 0n,
      canonicalTransactionCbor: encodeMidgardNativeTxCanonical(tx),
      resolved: {
        priorRoot,
        transactionId: priorTxId,
        outputIndex: 0,
        descriptorCborHex: resolvedDesc!.descriptorCbor.toString("hex"),
        outputCborHex: output.toString("hex"),
        membershipProofCborHex: proof.toCBOR().toString("hex"),
        membershipProof: Data.from(proof.toCBOR().toString("hex"), SDK.Proof),
      },
    });
    expect(evidence.route).toBe("witness_scan");
    expect(evidence.paymentCredentialHex).toBe(owner.keyHash);
    expect(evidence.signerPresent).toBe(false);
  });

  it("skips truly non-canonical prior-ledger outputs without crashing or misclassifying", async () => {
    const badOutRef = encodeMidgardSpendInputItem({
      txId: Buffer.alloc(32, 0x77),
      outputIndex: 0,
    });
    expect(
      resolveSpendInputDescriptor({
        outRef: badOutRef,
        output: Buffer.from("a0", "hex"),
        label: "test-non-canonical",
      }),
    ).toBeUndefined();

    // Replay over a block whose predecessor holds a non-canonical output at the
    // spent key: must return zero findings rather than throwing or claiming
    // `script_credential`.
    const fixture = await block(
      [{ input: { spendInputs: [SPENT.outRef], fee: 7n }, applied: true }],
      [SPENT, OTHER],
    );
    const predecessor = completeCanonicalReplayPredecessorStoreLedger(fixture)!;
    const tamperedPredecessor: Ledger = {
      root: predecessor.root,
      apply: (mutations) => predecessor.apply(mutations),
      entries: (options) => predecessor.entries(options),
      read: async (keys) => {
        const modified = new Map(await predecessor.read(keys));
        const keyHex = SPENT.outRef.toString("hex");
        const entry = modified.get(keyHex);
        if (entry !== undefined) {
          modified.set(keyHex, { ...entry, output: Buffer.from("a0", "hex") });
        }
        return modified;
      },
    };
    const event = spendInputSignerReplayEvent(
      fixture.evidence.reconstruction.transactions[0]!,
    )!;
    await expect(
      spendInputSignerFindings({
        block: fixture.evidence,
        predecessor: tamperedPredecessor,
        event,
      }),
    ).resolves.toEqual([]);
  });
});

describe("spendInputSignerMissing Wave-2 emulator lifecycles", () => {
  it("proves accepted fault using PublishedChunkInclusion, staged pre-state Arms 1-2 (chunked), and PublishedChunkMembership on step-02", async () => {
    const harness = await makeFaultProofEmulatorHarness({
      contractOptions: {
        realSpendInputSignerMissing: true,
        alwaysFraudProofCatalogue: true,
      },
      registerAdditionalRewardAccounts: registerChunkedVerifyRewardAccount,
    });
    const family = await registeredContracts(harness);
    const owner = ed25519Keypair(0x41);
    const priorTxId = "61".repeat(32);
    const outRefBytes = encodeMidgardSpendInputItem({
      txId: Buffer.from(priorTxId, "hex"),
      outputIndex: 0,
    });
    const output = encodeMidgardTxOutput({
      address: Buffer.concat([
        Buffer.from([0x60]),
        Buffer.from(owner.keyHash, "hex"),
      ]),
      value: { lovelace: 2_000_000n, assets: new Map() },
    });
    const desc = resolveSpendInputDescriptor({
      outRef: outRefBytes,
      output,
      label: "chunked-prior",
    })!;
    const store = new Store(undefined);
    await store.ready();
    const trie = new Trie(store);
    await trie.insert(outRefBytes, desc.descriptorCbor);
    // Second entry guarantees a non-empty MPF proof so chunk publication works.
    await trie.insert(
      encodeMidgardSpendInputItem({
        txId: Buffer.alloc(32, 0xee),
        outputIndex: 0,
      }),
      desc.descriptorCbor,
    );
    const priorProof = await trie.prove(outRefBytes);
    const priorRoot = Buffer.from(trie.hash).toString("hex");

    const nativeTx = signedNativeTx({
      outRefBytes,
      fee: 19n,
      witnesses: () => [garbageWitness(0)],
    });
    const decoyTx = makeNativeTx({ spendInputCbors: [], fee: 23n });
    const nativeTxId = computeMidgardNativeTxId(nativeTx).toString("hex");
    const predecessor = await setupFraudulentBlock({
      funderLucid: harness.funderLucid,
      emulator: harness.emulator,
      contracts: harness.contracts,
      catalogue: family.catalogue,
      fixture: {
        transactionsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
        l2TransactionCount: 0n,
        utxosRoot: priorRoot,
        headerDurationMs: EMULATOR_HEADER_CLOCK_HEADROOM_MS,
      },
    });
    const blockFixture = await buildDecodingBlockFixture({
      operatorVkey: predecessor.header.operatorVkey,
      startTime: BigInt(
        emulatorSuccessorHeaderStart({
          predecessorEndTime: predecessor.header.endTime,
          emulator: harness.emulator,
        }),
      ),
      priorLedgerRoot: priorRoot,
      subject: { kind: "normal", nativeTx },
      additionalTransactions: [decoyTx],
    });
    const header = {
      ...blockFixture.header,
      prevUtxosRoot: priorRoot,
      utxosRoot: priorRoot,
      prevHeaderHash: predecessor.headerHash,
    };
    const target = await submitSuccessorBlockTx({
      lucid: harness.funderLucid,
      emulator: harness.emulator,
      contracts: harness.contracts,
      anchorBlockUnit: predecessor.stateQueueBlockUnit,
      header,
      hubOracle: predecessor.hubOracle,
      scheduler: predecessor.scheduler,
      activeOperatorNode: predecessor.activeOperatorNode,
      activeOperatorNodeUnit: predecessor.activeOperatorNodeUnit,
    });
    const preState = await eventPreState(
      blockFixture.reconstruction,
      target.header,
      { L2TransactionEventKey: { tx_id: nativeTxId } },
    );
    const evidence = prepareSpendInputSignerMissingEvidence({
      subject: acceptedVerdictSubject(nativeTxId),
      inputIndex: 0n,
      canonicalTransactionCbor: encodeMidgardNativeTxCanonical(nativeTx),
      resolved: {
        priorRoot,
        transactionId: priorTxId,
        outputIndex: 0,
        descriptorCborHex: desc.descriptorCbor.toString("hex"),
        outputCborHex: output.toString("hex"),
        membershipProofCborHex: priorProof.toCBOR().toString("hex"),
        membershipProof: Data.from(
          priorProof.toCBOR().toString("hex"),
          SDK.Proof,
        ),
      },
    });

    const { references, certificateReference } = await publishReferences(
      harness,
      family,
      "spend-wave2-chunked",
    );
    const run = familyDriver(harness, family, references, certificateReference);
    const thread = await run.initThread(target.successorOutRef);

    // 1. Step-01 accepted via PublishedChunkInclusion.
    const step01Chunks = await publishProofChunks({
      lucid: harness.proverLucid,
      signer: harness.proverSigner,
      proofCbor: blockFixture.txInclusion!.txMembershipProofCbor,
    });
    expect(step01Chunks.chunks.length).toBeGreaterThan(0);
    const [txHash0, outIdx0] = thread.threadOutRef.split("#");
    const [threadUtxo0] = await harness.proverLucid.utxosByOutRef([
      { txHash: txHash0!, outputIndex: Number(outIdx0) },
    ]);
    const step01 = await buildAndSubmit(
      buildSpendInputSignerMissingStep01Accepted,
      {
        lucid: harness.proverLucid,
        blueprint: harness.realBlueprint,
        network,
        contracts: family.contracts,
        signer: harness.proverSigner,
        evidence,
        threadUtxo: threadUtxo0!,
        threadToken: {
          unit: thread.result.computationThreadUnit,
          fraudulentHeaderHash: thread.result.fraudulentHeaderHash,
        },
        stateQueueBlockOutRef: target.successorOutRef,
        txInclusion: blockFixture.txInclusion!,
        publishedProofChunks: step01Chunks.chunks,
        referenceScriptUtxo: references[0]!,
        witnessReferenceScripts: harness.witnessReferenceScripts,
      },
    );

    // 2-3. Step-01-pre-state Arm 1 (StageEvent) and Arm 2 (FinishStep) via PublishedChunkMembership.
    const preStateCommon = {
      lucid: harness.proverLucid,
      blueprint: harness.realBlueprint,
      network,
      contracts: family.contracts,
      categoryId: family.category.categoryId,
      signer: harness.proverSigner,
      evidence,
      preState,
      referenceScriptUtxo: references[1]!,
      witnessReferenceScripts: harness.witnessReferenceScripts,
    };
    const eventChunks = await publishProofChunks({
      lucid: harness.proverLucid,
      signer: harness.proverSigner,
      proofCbor: Data.to(preState.eventMembership.proof, SDK.Proof),
    });
    const staged = await buildAndSubmit(
      buildSpendInputSignerMissingStep01PreState,
      {
        ...preStateCommon,
        threadOutRef: step01.nextThreadOutRef,
        publishedProofChunks: eventChunks.chunks,
      },
    );
    expect(staged.stage).toBe("step01PreState");

    const stepChunks = await publishProofChunks({
      lucid: harness.proverLucid,
      signer: harness.proverSigner,
      proofCbor: Data.to(preState.stepMembership.proof, SDK.Proof),
    });
    const finished = await buildAndSubmit(
      buildSpendInputSignerMissingStep01PreState,
      {
        ...preStateCommon,
        threadOutRef: staged.nextThreadOutRef,
        publishedProofChunks: stepChunks.chunks,
      },
    );
    expect(finished.stage).toBe("step02");

    // 4. Step-02 via PublishedChunkMembership.
    const ledgerChunks = await publishProofChunks({
      lucid: harness.proverLucid,
      signer: harness.proverSigner,
      proofCbor: priorProof.toCBOR().toString("hex"),
    });
    const step02 = await submitTurns(buildSpendInputSignerMissingStep02, {
      lucid: harness.proverLucid,
      blueprint: harness.realBlueprint,
      network,
      contracts: family.contracts,
      categoryId: family.category.categoryId,
      signer: harness.proverSigner,
      threadOutRef: finished.nextThreadOutRef,
      evidence,
      nativeTxCompactCbor: encodeMidgardNativeTxCompact(
        nativeTx.compact,
      ).toString("hex"),
      witnessSetCompactCbor: witnessSetCompactHex(nativeTx),
      referenceScriptUtxo: references[2]!,
      certificateReferenceScriptUtxo: certificateReference,
      membershipReferenceScriptUtxo:
        harness.witnessReferenceScripts.phasMembershipWithdraw!,
      chunkedVerifyReferenceScriptUtxo:
        harness.witnessReferenceScripts.chunkedVerifyWithdraw!,
      witnessReferenceScripts: harness.witnessReferenceScripts,
      publishedProofChunks: ledgerChunks.chunks,
    });
    expect(step02.stage).toBe("scanning");

    const scanned = await run.scanToTerminal(
      step02.nextThreadOutRef,
      evidence,
      encodeMidgardNativeTxCompact(nativeTx.compact).toString("hex"),
      witnessSetCompactHex(nativeTx),
    );
    const minted = await run.terminal(scanned.threadOutRef, evidence);
    expect(minted.fraudProofUnit).toContain(family.category.categoryId);
  }, 600_000);

  it("runs step-01-pre-state Arms 1-2 self-loop via phas on a forced Dir B script-credential subject", async () => {
    const harness = await makeFaultProofEmulatorHarness({
      contractOptions: {
        realSpendInputSignerMissing: true,
        alwaysFraudProofCatalogue: true,
      },
    });
    const family = await registeredContracts(harness);
    const ledger = await priorLedgerFor("77".repeat(28), "81".repeat(32), 0x70);
    const tx = signedNativeTx({
      outRefBytes: ledger.outRefBytes,
      fee: 11n,
      witnesses: () => [],
    });
    const forced = await commitForcedBlock(
      harness,
      family,
      tx,
      ledger.priorRoot,
      { SpendInputSignerMissing: { input_index: 0n } },
      "b1",
    );
    const evidence = prepareSpendInputSignerMissingEvidence({
      subject: forced.subject,
      inputIndex: 0n,
      canonicalTransactionCbor: encodeMidgardNativeTxCanonical(tx),
      resolved: ledger.resolved,
    });
    const { references, certificateReference } = await publishReferences(
      harness,
      family,
      "spend-wave2-phas",
    );
    const run = familyDriver(harness, family, references, certificateReference);
    const thread = await run.initThread(forced.blockOutRef);
    const step01 = await run.step01Forced(
      thread.threadOutRef,
      evidence,
      forced.forcedSource,
    );
    const phasCommon = {
      lucid: harness.proverLucid,
      blueprint: harness.realBlueprint,
      network,
      contracts: family.contracts,
      categoryId: family.category.categoryId,
      signer: harness.proverSigner,
      evidence,
      preState: forced.preState,
      referenceScriptUtxo: references[1]!,
      witnessReferenceScripts: harness.witnessReferenceScripts,
    };
    const arm1 = await buildAndSubmit(
      buildSpendInputSignerMissingStep01PreState,
      { ...phasCommon, threadOutRef: step01.nextThreadOutRef, staged: true },
    );
    expect(arm1.stage).toBe("step01PreState");
    const arm2 = await buildAndSubmit(
      buildSpendInputSignerMissingStep01PreState,
      { ...phasCommon, threadOutRef: arm1.nextThreadOutRef },
    );
    expect(arm2.stage).toBe("step02");
    const step02 = await run.step02(
      arm2.nextThreadOutRef,
      evidence,
      forced.compactCbor,
      forced.witnessSetCompactCbor,
    );
    expect(step02.stage).toBe("terminal");
    const minted = await run.terminal(step02.nextThreadOutRef, evidence);
    expect(minted.fraudProofUnit).toContain(family.category.categoryId);
  }, 600_000);
});
