import { sign } from "node:crypto";

import {
  computeMidgardNativeTxId,
  encodeCbor,
  encodeMidgardAddressWitnessItem,
  encodeMidgardNativeTxCanonical,
  encodeMidgardNativeTxCompact,
} from "@al-ft/midgard-core";
import {
  encodeMidgardForcedTxCanonical,
  materializeMidgardForcedTxFromCanonical,
} from "@al-ft/midgard-core/codec/forced";
import {
  acceptedVerdictSubject,
  forcedVerdictSubject,
  type VerdictSubject,
} from "@al-ft/midgard-sdk/fraud-proof";
import { describe, expect, it } from "vitest";

import {
  classifySpendInputSignerMissingFinding,
  SPEND_INPUT_SIGNER_MISSING_ID,
  type SpendInputSignerMissingEvidence,
} from "../src/spend-input-signer-missing/spend-input-signer-missing.js";
import { assertCompleteLifecycleCoverage } from "../src/testing/complete-lifecycle.js";
import { seedLedgerRoot } from "./helpers/spend-input-signer-event-chain.js";
import {
  commitAcceptedBlock,
  commitForcedBlock,
  publishReferences,
} from "./spend-input-signer-missing-lifecycle.commit-forced-block.js";
import {
  ACCEPTED_CREATOR,
  chainFinding,
  measuredPreState,
  openChainThread,
  preStateSubstitutions,
  proveToTerminal,
  spendOf,
} from "./spend-input-signer-missing-lifecycle.event-chain.js";
import { familyDriver } from "./spend-input-signer-missing-lifecycle.family-driver.js";
import {
  AUTHENTICATION_SEAMS,
  coverage,
  ed25519Keypair,
  expectRefusedOnChain,
  FAMILY,
  garbageWitness,
  HONEST_ACCEPTED_WITNESSES,
  MAXIMUM_WITNESSES,
  measuredOn,
  newHarness,
  PHYSICAL_STEPS,
  prepareSpendInputSignerMissingEvidence,
  priorLedgerFor,
  REASON,
  recordMeasurements,
  registeredContracts,
  signedNativeTx,
  witnessSetCompactHex,
} from "./spend-input-signer-missing-lifecycle.registered-contracts.js";
import { submitScanWithForeignCertificate } from "./spend-input-signer-missing-lifecycle.submit-scan-with-foreign-certificate.js";
import { expectOnchainRefusal } from "./support/emulator/expect-onchain-refusal.js";
import { transitionTraceOutRef } from "./support/emulator/header-fixtures.js";
import { makeNativeTx } from "./support/emulator/native-tx.js";
import { pinStepTranscript } from "./support/step-transcript.js";

describe("spendInputSignerMissing registered-chain lifecycle", () => {
  it("runs the accepted 318-witness maximum from Init through proof mint, cancelling every physical step", async () => {
    pinStepTranscript();
    const harness = await newHarness();
    const family = await registeredContracts(harness);
    const paymentCredential = Buffer.alloc(28, 0x51).toString("hex");
    const prior = await priorLedgerFor(paymentCredential, "ab".repeat(32));
    const nativeTx = makeNativeTx({
      spendInputCbors: [prior.outRefBytes],
      fee: 7n,
      addrTxWitsPreimageCbor: encodeCbor(
        Array.from({ length: MAXIMUM_WITNESSES }, (_unused, index) =>
          garbageWitness(index),
        ),
      ),
    });
    const block = await commitAcceptedBlock(
      harness,
      family,
      nativeTx,
      prior.priorRoot,
    );
    const evidence = prepareSpendInputSignerMissingEvidence({
      subject: acceptedVerdictSubject(block.nativeTxId),
      inputIndex: 0n,
      canonicalTransactionCbor: encodeMidgardNativeTxCanonical(nativeTx),
      resolved: prior.resolved,
    });
    expect(evidence.witnessCarriage).toBe("Certified");
    // 318 witnesses in 32-witness batches: nine full batches and a last one
    // of 30.
    expect(evidence.checkpoints).toHaveLength(10);
    coverage.scenario("maximum_supported_evidence");

    const { references, certificateReference } = await publishReferences(
      harness,
      family,
      FAMILY,
      true,
    );
    const run = familyDriver(harness, family, references, certificateReference);
    const measured = measuredOn(harness);

    const thread = await measured("accepted-init", () =>
      run.initThread(block.blockOutRef),
    );
    const step01 = await measured("accepted-step01", () =>
      run.step01Accepted(
        thread,
        evidence,
        block.blockOutRef,
        block.txInclusion,
      ),
    );
    const preStated = await measuredPreState(harness, family, "accepted", () =>
      run.step01PreState(step01.nextThreadOutRef, evidence, block.preState),
    );
    const step02 = await measured("accepted-step02", () =>
      run.step02(
        preStated.nextThreadOutRef,
        evidence,
        block.compactCbor,
        block.witnessSetCompactCbor,
      ),
    );
    const { scans, threadOutRef } = await run.scanToTerminal(
      step02.nextThreadOutRef,
      evidence,
      block.compactCbor,
      block.witnessSetCompactCbor,
    );
    // The opening turn and nine resumptions, each from nothing but the
    // checkpoint digest the previous transaction committed and the redeemer's
    // re-supplied checkpoint bytes.
    expect(scans).toHaveLength(10);
    expect(scans.map((scan) => scan.result.nextCursor)).toEqual([
      32, 64, 96, 128, 160, 192, 224, 256, 288, 318,
    ]);
    scans.forEach((scan, index) =>
      recordMeasurements(
        `accepted-scan-${index.toString().padStart(2, "0")}`,
        scan,
      ),
    );
    coverage.resumed();
    const proof = await measured("accepted-terminal-proof-mint", () =>
      run.terminal(threadOutRef, evidence),
    );
    expect(proof.fraudProofUnit).toBeTruthy();
    coverage.reason(REASON, "accepted_invalid");
    coverage.scenario("wrongful_acceptance_success");

    // Cancel from every physical step, at the scan both before its opening
    // turn and at a resumed position, on fresh threads over the same block.
    // The chunks the maximum run published above are reused, so only the
    // cancels themselves are measured.
    const cancelTargets = [
      "step01",
      "step01-pre-state",
      "step02",
      "scan-opening",
      "scan-resumed",
      "terminal",
    ] as const;
    for (const cancelTarget of cancelTargets) {
      const reached = (target: (typeof cancelTargets)[number]) =>
        cancelTargets.indexOf(cancelTarget) > cancelTargets.indexOf(target);
      const thread = await run.initThread(block.blockOutRef);
      let outRef = thread.threadOutRef;
      if (reached("step01")) {
        outRef = (
          await run.step01Accepted(
            thread,
            evidence,
            block.blockOutRef,
            block.txInclusion,
          )
        ).nextThreadOutRef;
      }
      if (reached("step01-pre-state")) {
        outRef = (await run.step01PreState(outRef, evidence, block.preState))
          .nextThreadOutRef;
      }
      if (reached("step02")) {
        outRef = (
          await run.step02(
            outRef,
            evidence,
            block.compactCbor,
            block.witnessSetCompactCbor,
          )
        ).nextThreadOutRef;
      }
      if (cancelTarget === "scan-resumed" || cancelTarget === "terminal") {
        for (;;) {
          const scan = await run.scan(
            outRef,
            evidence,
            block.compactCbor,
            block.witnessSetCompactCbor,
          );
          outRef = scan.nextThreadOutRef;
          if (cancelTarget === "scan-resumed" || scan.stage === "terminal")
            break;
        }
      }
      const referenceIndex = {
        step01: 0,
        "step01-pre-state": 1,
        step02: 2,
        "scan-opening": 3,
        "scan-resumed": 3,
        terminal: 4,
      }[cancelTarget];
      await measured(`cancel-${cancelTarget}`, () =>
        run.cancel(outRef, referenceIndex),
      );
      coverage.cancelled(PHYSICAL_STEPS[referenceIndex]!);
    }
    const removal = await run.removal(block.headerHash);
    expect(removal.result.fraudCategoryId).toBe(SPEND_INPUT_SIGNER_MISSING_ID);
    recordMeasurements("accepted-remove", removal);
    coverage.scenario("permanent_proof_token_and_descendant_removal");
  }, 900_000);

  it("runs a forced wrongful rejection with a valid matching signature through removal", async () => {
    const harness = await newHarness();
    const family = await registeredContracts(harness);
    const signerKey = ed25519Keypair(7);
    const prior = await priorLedgerFor(signerKey.keyHash, "cd".repeat(32));
    const nativeTx = signedNativeTx({
      outRefBytes: prior.outRefBytes,
      fee: 7n,
      witnesses: (txId) => [
        encodeMidgardAddressWitnessItem({
          verificationKey: signerKey.verificationKey,
          signature: sign(null, txId, signerKey.privateKey),
        }),
      ],
    });
    const reason = { SpendInputSignerMissing: { input_index: 0n } } as const;
    const block = await commitForcedBlock(
      harness,
      family,
      nativeTx,
      prior.priorRoot,
      reason,
      "f7",
    );
    const evidence = prepareSpendInputSignerMissingEvidence({
      subject: block.subject,
      inputIndex: 0n,
      canonicalTransactionCbor: encodeMidgardNativeTxCanonical(nativeTx),
      resolved: prior.resolved,
    });
    expect(evidence.signerRequired).toBe(true);
    expect(evidence.signerPresent).toBe(true);
    const { references, certificateReference } = await publishReferences(
      harness,
      family,
      `${FAMILY}-forced`,
      false,
    );
    const run = familyDriver(harness, family, references, certificateReference);
    const measured = measuredOn(harness);
    const thread = await measured("forced-init", () =>
      run.initThread(block.blockOutRef),
    );
    const step01 = await measured("forced-step01", () =>
      run.step01Forced(thread.threadOutRef, evidence, block.forcedSource),
    );
    const preStated = await measuredPreState(harness, family, "forced", () =>
      run.step01PreState(step01.nextThreadOutRef, evidence, block.preState),
    );
    const step02 = await measured("forced-step02", () =>
      run.step02(
        preStated.nextThreadOutRef,
        evidence,
        block.compactCbor,
        block.witnessSetCompactCbor,
      ),
    );
    const scan = await measured("forced-scan", () =>
      run.scan(
        step02.nextThreadOutRef,
        evidence,
        block.compactCbor,
        block.witnessSetCompactCbor,
      ),
    );
    expect(scan.stage).toBe("terminal");
    const proof = await measured("forced-terminal-proof-mint", () =>
      run.terminal(scan.nextThreadOutRef, evidence),
    );
    expect(proof.fraudProofUnit).toBeTruthy();
    coverage.reason(REASON, "forced_rejection_wrong");
    coverage.scenario("wrongful_forced_rejection_success");
    const removal = await run.removal(block.headerHash);
    expect(removal.result.fraudCategoryId).toBe(SPEND_INPUT_SIGNER_MISSING_ID);
    recordMeasurements("forced-remove", removal);
  }, 600_000);

  it("refuses an honest accepted block, every substituted accepted seam, and a mutated spend coordinate on chain", async () => {
    const harness = await newHarness();
    const family = await registeredContracts(harness);
    // The credential's key signs the transaction from the last position of a
    // certified 160-witness field: the block is honest, so no acceptance
    // thread may close, however far the scan has to walk to learn it.
    const signerKey = ed25519Keypair(9);
    const prior = await priorLedgerFor(signerKey.keyHash, "ef".repeat(32));
    const nativeTx = signedNativeTx({
      outRefBytes: prior.outRefBytes,
      fee: 9n,
      witnesses: (txId) => [
        ...Array.from({ length: HONEST_ACCEPTED_WITNESSES - 1 }, (_u, index) =>
          garbageWitness(index),
        ),
        encodeMidgardAddressWitnessItem({
          verificationKey: signerKey.verificationKey,
          signature: sign(null, txId, signerKey.privateKey),
        }),
      ],
    });
    const block = await commitAcceptedBlock(
      harness,
      family,
      nativeTx,
      prior.priorRoot,
    );
    const accepted = acceptedVerdictSubject(block.nativeTxId);
    // Off chain the package refuses to prepare evidence that does not
    // contradict the verdict; the honest run below carries the authenticated
    // material under the accepted subject anyway, so the refusal is the
    // chain's.
    expect(() =>
      prepareSpendInputSignerMissingEvidence({
        subject: accepted,
        inputIndex: 0n,
        canonicalTransactionCbor: encodeMidgardNativeTxCanonical(nativeTx),
        resolved: prior.resolved,
      }),
    ).toThrow(/agrees with the operator verdict/u);
    const contradicting = prepareSpendInputSignerMissingEvidence({
      subject: forcedVerdictSubject({
        transactionId: block.nativeTxId,
        sourceKey: transitionTraceOutRef("f9"),
        rejectionReason: { SpendInputSignerMissing: { input_index: 0n } },
      }),
      inputIndex: 0n,
      canonicalTransactionCbor: encodeMidgardNativeTxCanonical(nativeTx),
      resolved: prior.resolved,
    });
    expect(contradicting.signerPresent).toBe(true);
    expect(contradicting.witnessCarriage).toBe("Certified");
    expect(contradicting.checkpoints).toHaveLength(5);
    const honest: SpendInputSignerMissingEvidence = {
      ...contradicting,
      subject: accepted,
      canonicalTransactionCborHex:
        encodeMidgardNativeTxCanonical(nativeTx).toString("hex"),
    };
    const { references, certificateReference } = await publishReferences(
      harness,
      family,
      `${FAMILY}-honest`,
      false,
    );
    const run = familyDriver(harness, family, references, certificateReference);

    const thread = await run.initThread(block.blockOutRef);
    // Transaction membership: a foreign transactions root cannot bind the
    // header's counted root, whatever proof rides with it.
    await expectRefusedOnChain(() =>
      run.step01Accepted(thread, honest, block.blockOutRef, {
        ...block.txInclusion,
        transactionsPhasRoot: "11".repeat(32),
      }),
    );
    coverage.seamMutated("tx_membership");
    const bound = await run.step01PreState(
      (
        await run.step01Accepted(
          thread,
          honest,
          block.blockOutRef,
          block.txInclusion,
        )
      ).nextThreadOutRef,
      honest,
      block.preState,
    );
    // Prior-output membership: a descriptor for another output under the same
    // out-ref is not a member of the bound prior root.
    const foreign = await priorLedgerFor(
      Buffer.alloc(28, 0x77).toString("hex"),
      "ef".repeat(32),
    );
    await expectRefusedOnChain(() =>
      run.step02(
        bound.nextThreadOutRef,
        {
          ...honest,
          resolved: {
            ...honest.resolved!,
            descriptorCborHex: foreign.resolved.descriptorCborHex,
            outputCborHex: foreign.resolved.outputCborHex,
          },
        },
        block.compactCbor,
        block.witnessSetCompactCbor,
      ),
    );
    coverage.seamMutated("prior_output_membership");
    const authenticated = await run.step02(
      bound.nextThreadOutRef,
      honest,
      block.compactCbor,
      block.witnessSetCompactCbor,
    );
    // Field certificate: a certificate honestly minted over another
    // transaction's witness field, presented under this transaction's compact
    // structure and witness set, wears the wrong field hash and is refused at
    // the door.
    const foreignTx = makeNativeTx({
      spendInputCbors: [prior.outRefBytes],
      fee: 11n,
      addrTxWitsPreimageCbor: encodeCbor(
        Array.from({ length: HONEST_ACCEPTED_WITNESSES }, (_u, index) =>
          garbageWitness(index + 1_000),
        ),
      ),
    });
    const foreignEvidence = prepareSpendInputSignerMissingEvidence({
      subject: acceptedVerdictSubject(
        computeMidgardNativeTxId(foreignTx).toString("hex"),
      ),
      inputIndex: 0n,
      canonicalTransactionCbor: encodeMidgardNativeTxCanonical(foreignTx),
      resolved: prior.resolved,
    });
    expect(foreignEvidence.witnessCarriage).toBe("Certified");
    await expectRefusedOnChain(() =>
      submitScanWithForeignCertificate({
        harness,
        family,
        threadOutRef: authenticated.nextThreadOutRef,
        evidence: honest,
        nativeTxCompactCbor: block.compactCbor,
        witnessSetCompactCbor: block.witnessSetCompactCbor,
        foreign: {
          evidence: foreignEvidence,
          nativeTxCompactCbor: encodeMidgardNativeTxCompact(
            foreignTx.compact,
          ).toString("hex"),
          witnessSetCompactCbor: witnessSetCompactHex(foreignTx),
        },
        referenceScriptUtxo: references[3]!,
        certificateReference,
      }),
    );
    coverage.seamMutated("field_certificate");
    const { scans, threadOutRef } = await run.scanToTerminal(
      authenticated.nextThreadOutRef,
      honest,
      block.compactCbor,
      block.witnessSetCompactCbor,
    );
    // The valid signature sits in the fifth batch: the opening turn and four
    // real resumptions before the scan finds it and terminates.
    expect(scans).toHaveLength(5);
    // The family builder refuses to finalize a terminal that agrees with the
    // block, and the generic finalizer is refused by the validator itself.
    await expect(run.terminal(threadOutRef, honest)).rejects.toThrow(
      /does not contradict the block/u,
    );
    await expectRefusedOnChain(() => run.finalizeDirect(threadOutRef));
    coverage.scenario("honest_accepted_block_refusal");
    coverage.reason(REASON);

    // Spend coordinate: step 01 binds whatever coordinate the redeemer names;
    // step 02 selects it from the authenticated field and a one-input
    // transaction has no item 1.
    const mutated = await run.initThread(block.blockOutRef);
    const boundOutOfRange = await run.step01PreState(
      (
        await run.step01Accepted(
          mutated,
          { ...honest, inputIndex: 1n },
          block.blockOutRef,
          block.txInclusion,
        )
      ).nextThreadOutRef,
      { ...honest, inputIndex: 1n },
      block.preState,
    );
    await expectRefusedOnChain(() =>
      run.step02(
        boundOutOfRange.nextThreadOutRef,
        { ...honest, inputIndex: 1n },
        block.compactCbor,
        block.witnessSetCompactCbor,
      ),
    );
    coverage.scenario("reason_or_subject_coordinate_mutation");
  }, 900_000);

  it("refuses an honest forced rejection, a mutated forced reason coordinate, and a substituted forced leaf on chain", async () => {
    const harness = await newHarness();
    const family = await registeredContracts(harness);
    // Both Wave 3 mutations in one witness field: a valid signature from the
    // wrong key, and the right key with an invalid signature. Neither enters
    // the frontier, so the operator's rejection is exactly right.
    const signerKey = ed25519Keypair(11);
    const strangerKey = ed25519Keypair(12);
    const prior = await priorLedgerFor(signerKey.keyHash, "1a".repeat(32));
    const nativeTx = signedNativeTx({
      outRefBytes: prior.outRefBytes,
      fee: 13n,
      witnesses: (txId) => [
        encodeMidgardAddressWitnessItem({
          verificationKey: strangerKey.verificationKey,
          signature: sign(null, txId, strangerKey.privateKey),
        }),
        encodeMidgardAddressWitnessItem({
          verificationKey: signerKey.verificationKey,
          signature: Buffer.alloc(64, 0xff),
        }),
      ],
    });
    const reason = { SpendInputSignerMissing: { input_index: 0n } } as const;
    const block = await commitForcedBlock(
      harness,
      family,
      nativeTx,
      prior.priorRoot,
      reason,
      "fb",
    );
    expect(() =>
      prepareSpendInputSignerMissingEvidence({
        subject: block.subject,
        inputIndex: 0n,
        canonicalTransactionCbor: encodeMidgardNativeTxCanonical(nativeTx),
        resolved: prior.resolved,
      }),
    ).toThrow(/agrees with the operator verdict/u);
    const contradicting = prepareSpendInputSignerMissingEvidence({
      subject: acceptedVerdictSubject(block.nativeTxId),
      inputIndex: 0n,
      canonicalTransactionCbor: encodeMidgardNativeTxCanonical(nativeTx),
      resolved: prior.resolved,
    });
    // The stranger's signature verifies, but for the wrong credential; the
    // credential's own witness never verifies.
    expect(contradicting.signerPresent).toBe(false);
    const honest: SpendInputSignerMissingEvidence = {
      ...contradicting,
      subject: block.subject,
      canonicalTransactionCborHex: encodeMidgardForcedTxCanonical(
        materializeMidgardForcedTxFromCanonical(nativeTx),
      ).toString("hex"),
    };
    // Classification refuses another family's typed reason outright.
    expect(() =>
      classifySpendInputSignerMissingFinding({
        subject: forcedVerdictSubject({
          transactionId: block.nativeTxId,
          sourceKey: block.sourceKey,
          rejectionReason: "ObserversForbiddenOnUntaggedNetwork",
        }),
        inputIndex: 0n,
      }),
    ).toThrow(/wrong typed rejection reason/u);
    const { references, certificateReference } = await publishReferences(
      harness,
      family,
      `${FAMILY}-honest-forced`,
      false,
    );
    const run = familyDriver(harness, family, references, certificateReference);
    const thread = await run.initThread(block.blockOutRef);
    // Forced leaf: a leaf carrying another verdict is not in the forced root.
    await expectRefusedOnChain(() =>
      run.step01Forced(thread.threadOutRef, honest, {
        ...block.forcedSource,
        membership: {
          ...block.membership,
          value: { ...block.membership.value, verdict: "ForcedTxValid" },
        },
      }),
    );
    coverage.seamMutated("forced_leaf");
    // Reason coordinate: the leaf rejects input 0; a thread claiming the same
    // reason at input 1 is refused by the exact-reason bind.
    const shifted: VerdictSubject = forcedVerdictSubject({
      transactionId: block.nativeTxId,
      sourceKey: block.sourceKey,
      rejectionReason: { SpendInputSignerMissing: { input_index: 1n } },
    });
    await expectRefusedOnChain(() =>
      run.step01Forced(
        thread.threadOutRef,
        { ...honest, subject: shifted, inputIndex: 1n },
        block.forcedSource,
      ),
    );
    coverage.scenario("reason_or_subject_coordinate_mutation");
    const bound = await run.step01PreState(
      (await run.step01Forced(thread.threadOutRef, honest, block.forcedSource))
        .nextThreadOutRef,
      honest,
      block.preState,
    );
    // Credential seam: a pub-key coordinate whose signer really is missing
    // cannot skip the witness scan through the direct exit; the validator
    // classifies the resolved credential itself.
    await expectRefusedOnChain(() =>
      run.step02(
        bound.nextThreadOutRef,
        {
          ...honest,
          route: "script_credential",
          signerRequired: false,
          signerPresent: false,
        },
        block.compactCbor,
        block.witnessSetCompactCbor,
      ),
    );
    coverage.seamMutated("credential");
    const authenticated = await run.step02(
      bound.nextThreadOutRef,
      honest,
      block.compactCbor,
      block.witnessSetCompactCbor,
    );
    const scan = await run.scan(
      authenticated.nextThreadOutRef,
      honest,
      block.compactCbor,
      block.witnessSetCompactCbor,
    );
    expect(scan.stage).toBe("terminal");
    await expect(run.terminal(scan.nextThreadOutRef, honest)).rejects.toThrow(
      /does not contradict the block/u,
    );
    await expectRefusedOnChain(() => run.finalizeDirect(scan.nextThreadOutRef));
    coverage.scenario("honest_forced_rejection_refusal");
  }, 600_000);

  it("proves a forced rejection over a script-locked spend input through the direct terminal route and refuses the scan door for it", async () => {
    const harness = await newHarness();
    const family = await registeredContracts(harness);
    // The operator rejected a transaction whose spend input is script-locked:
    // canonical validation authorizes a script credential with no signer, so
    // the rejection is wrong without any witness and step 02 closes at the
    // terminal directly.
    const scriptHash = Buffer.alloc(28, 0x5c).toString("hex");
    const prior = await priorLedgerFor(scriptHash, "e1".repeat(32), 0x70);
    const nativeTx = signedNativeTx({
      outRefBytes: prior.outRefBytes,
      fee: 17n,
      witnesses: () => [],
    });
    const reason = { SpendInputSignerMissing: { input_index: 0n } } as const;
    const block = await commitForcedBlock(
      harness,
      family,
      nativeTx,
      prior.priorRoot,
      reason,
      "f9",
    );
    const evidence = prepareSpendInputSignerMissingEvidence({
      subject: block.subject,
      inputIndex: 0n,
      canonicalTransactionCbor: encodeMidgardNativeTxCanonical(nativeTx),
      resolved: prior.resolved,
    });
    expect(evidence.route).toBe("script_credential");
    expect(evidence.signerRequired).toBe(false);
    const { references, certificateReference } = await publishReferences(
      harness,
      family,
      `${FAMILY}-forced-direct`,
      false,
    );
    const run = familyDriver(harness, family, references, certificateReference);
    const measured = measuredOn(harness);
    const thread = await measured("forced-direct-init", () =>
      run.initThread(block.blockOutRef),
    );
    const step01 = await measured("forced-direct-step01", () =>
      run.step01Forced(thread.threadOutRef, evidence, block.forcedSource),
    ).then(({ nextThreadOutRef }) =>
      measured("forced-direct-step01-pre-state", () =>
        run.step01PreState(nextThreadOutRef, evidence, block.preState),
      ),
    );
    // Credential seam: the same forced claim on this coordinate cannot take
    // the witness-scan door; the validator classifies the credential itself.
    await expectRefusedOnChain(() =>
      run.step02(
        step01.nextThreadOutRef,
        {
          ...evidence,
          route: "witness_scan",
          signerRequired: true,
          signerPresent: true,
          paymentCredentialHex: scriptHash,
        },
        block.compactCbor,
        block.witnessSetCompactCbor,
      ),
    );
    const step02 = await measured("forced-direct-step02-terminal-verdict", () =>
      run.step02(
        step01.nextThreadOutRef,
        evidence,
        block.compactCbor,
        block.witnessSetCompactCbor,
      ),
    );
    expect(step02.stage).toBe("terminal");
    expect(step02.route).toBe("script_credential");
    const proof = await measured("forced-direct-terminal-proof-mint", () =>
      run.terminal(step02.nextThreadOutRef, evidence),
    );
    expect(proof.fraudProofUnit).toBeTruthy();
    coverage.reason(REASON, "forced_rejection_wrong");
    coverage.scenario("wrongful_forced_rejection_success");
    const removal = await run.removal(block.headerHash);
    expect(removal.result.fraudCategoryId).toBe(SPEND_INPUT_SIGNER_MISSING_ID);
    recordMeasurements("forced-direct-remove", removal);
  }, 600_000);

  it("convicts an accepted unsigned spend of a key-locked output an earlier transaction of the block created, refusing every substituted pre-state opening on chain", async () => {
    const harness = await newHarness();
    const family = await registeredContracts(harness);
    const { chain, evidence, source, run, thread } = await openChainThread({
      harness,
      family,
      events: [ACCEPTED_CREATOR, spendOf(ACCEPTED_CREATOR, false, "normal")],
      evidenceFor: chainFinding,
      label: "same-block",
    });
    expect(evidence.subject).toEqual(
      acceptedVerdictSubject(chain.txs[1]!.txId),
    );
    // The input resolves only in the ledger the creator left behind.
    const blockStartRoot = await seedLedgerRoot();
    expect(evidence.priorRoot).not.toBe(blockStartRoot);
    const pending = (
      await run.step01Accepted(
        thread,
        evidence,
        chain.blockOutRef,
        source.acceptedInclusion!,
      )
    ).nextThreadOutRef;
    for (const { seam, substituted, check } of await preStateSubstitutions({
      chain,
      source,
      blockStartRoot,
    })) {
      await expectOnchainRefusal(
        () =>
          run.step01PreStateRaw({
            threadOutRef: pending,
            evidence,
            preState: source.preState,
            ...substituted,
          }),
        {
          refusedBy:
            "fraud_proofs/spend_input_signer_missing/step_01_pre_state",
          check,
        },
      );
      coverage.seamMutated(seam);
    }
    const terminal = await proveToTerminal({
      run,
      source,
      evidence,
      threadOutRef: pending,
    });
    expect(
      (await run.terminal(terminal, evidence)).fraudProofUnit,
    ).toBeTruthy();
    coverage.scenario("wrongful_acceptance_success");
    const removal = await run.removal(chain.headerHash);
    expect(removal.result.fraudCategoryId).toBe(SPEND_INPUT_SIGNER_MISSING_ID);
  }, 900_000);

  it("declares the complete lifecycle coverage it exercised", () => {
    // Recorded while the suites above ran, never pre-filled. The aggregate
    // field bound (32,768 bytes, 318 witnesses) is this family's consensus
    // bound, but no lifecycle transaction can present the adjacent 319-witness
    // field: the L2 codec refuses to lay it out and the door refuses its
    // certified view (`scan_refuses_an_adjacent_over_bound_witness_field`),
    // so the suite claims no adjacent bound of its own.
    assertCompleteLifecycleCoverage({
      coverage: coverage.snapshot(),
      expectedReasonArms: [REASON],
      authenticationSeams: [...AUTHENTICATION_SEAMS],
      cancellablePhysicalSteps: [...PHYSICAL_STEPS],
      resumable: true,
      hasAdjacentConsensusBound: false,
    });
  });
});
