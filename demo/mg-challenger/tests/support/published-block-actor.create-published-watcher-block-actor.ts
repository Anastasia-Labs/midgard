import { MIDGARD_CONSENSUS_PROFILE } from "@al-ft/midgard-core";
import { SELECTED_DEPLOYMENT_PROFILE } from "@al-ft/midgard-core/deployment-profile";
import * as SDK from "@al-ft/midgard-sdk";
import {
  CML,
  Data,
  type LucidEvolution,
  paymentCredentialOf,
  toUnit,
  type UTxO,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";
import {
  committeeSignerIndex,
  type DaLocalSignerConfig,
  daLocalSigners,
} from "mg-sequencer/da/local-signers";
import { availabilityParametersFromManifest } from "mg-sequencer/services/midgard-contracts.load-reference-script-auth-validator";
import {
  activateOperatorProgram,
  registerOperatorProgram,
} from "mg-sequencer/transactions/register-active-operator";
import { canActivateRegisteredOperatorImmediately } from "mg-sequencer/transactions/register-active-operator/activation";

import {
  CONSUMPTION_INDEX_GRACE_MS,
  EXPIRY_GRACE_MS,
  FRESH_TIP_MS,
  isLateSubmission,
  isUnansweredSubmission,
  type PublishedDaAttestationOutcome,
  type PublishedDaAttestOptions,
  PublishedTransactionExpiredError,
  PublishedTransactionSubmissionError,
  type PublishedWatcherActorDeployment,
  type PublishedWatcherBlock,
  requireDaSignerConfig,
} from "./published-block-actor.is-unanswered-submission.js";
import {
  awaitSharedSchedulerShift,
  continuedActiveOperatorDatum,
  operatorLifecycleStep,
  publisherOperatorFunding,
} from "./published-block-actor.operator-shift.js";
import {
  type PublishedDaTargetCorrection,
  type PublishedDaTransactionRecord,
  type PublishedHeaderConsumption,
  reconcilePublishedDaTargetConsumption,
} from "./published-da-target-consumption.js";

/** A real operator's registration, header commitments and DA attestations. */
export const createPublishedWatcherBlockActor = async ({
  deployment,
  lucid,
  daSignerConfig,
  signDaCommit,
  readConfirmedTransaction,
  readHeaderConsumptions,
  sharedScheduler,
  onStage = () => {},
}: {
  deployment: PublishedWatcherActorDeployment;
  lucid: LucidEvolution;
  /** The committee keys `commit` signs with; absent where a committee signs. */
  daSignerConfig?: DaLocalSignerConfig;
  /** External committee commit-signing callback for attached-stack fixtures. */
  signDaCommit?: (
    message: Uint8Array,
    committee: SDK.DaParamsDatum["committee"],
  ) => Promise<string> | string;
  readConfirmedTransaction?: (txHash: string) => Promise<{ cbor: string }>;
  /** Indexed spends of outputs carrying a unit; hints the reconciliation authenticates. */
  readHeaderConsumptions?: (
    unit: string,
  ) => Promise<PublishedHeaderConsumption[]>;
  /**
   * An operator sharing the scheduler with others, as on an attached stack:
   * onboarding waits for a shift that covers what remains of its work and
   * refreshes the scheduler into it; the publisher funds a bond shortfall.
   */
  sharedScheduler?: Parameters<typeof awaitSharedSchedulerShift>[0]["work"];
  onStage?: (name: string) => void;
}) => {
  const { contracts, chain, references } = deployment;
  // Appointments and commits set their lower bound a minute behind the wall
  // clock; the ledger checks it against its tip, so build on a fresh tip.
  const awaitFreshTip = () => chain.awaitLedgerTime(chain.now() - FRESH_TIP_MS);
  const address = await lucid.wallet().address();
  const awaitConfirmed = async (txHash: string) => {
    await lucid.awaitTx(txHash, 500);
  };
  /**
   * Wait for a transaction with a validity upper bound. Confirmation is the
   * appearance of its expected output; crossing the local bound plus indexing
   * grace without it requires canonical reconciliation before replacement.
   */
  const awaitLandedOrExpired = async ({
    label,
    txHash,
    expiryMs,
    landed,
  }: {
    label: string;
    txHash: string;
    expiryMs: number;
    landed: () => Promise<boolean>;
  }) => {
    for (;;) {
      if (await landed()) break;
      if (chain.now() > expiryMs + EXPIRY_GRACE_MS)
        throw new PublishedTransactionExpiredError(label, txHash, expiryMs);
      await chain.delaySlots(1);
    }
  };
  const outputLanded = (txHash: string) => async () =>
    (
      await lucid
        .config()
        .provider!.getUtxosByOutRef([{ txHash, outputIndex: 0 }])
    ).length === 1;
  const operatorVkey = paymentCredentialOf(address).hash;
  const one = async (scriptAddress: string, unit: string): Promise<UTxO> => {
    const values = await lucid.utxosAtWithUnit(scriptAddress, unit);
    if (values.length !== 1)
      throw new Error(`Expected one actual published state: ${unit}`);
    return values[0]!;
  };
  const reference = (name: string) => {
    const value = references.get(name);
    if (value === undefined)
      throw new Error(`Missing actual publication ${name}`);
    return value;
  };
  const plain = async () => {
    const value = (await lucid.wallet().getUtxos()).find(
      (u) =>
        u.datum == null &&
        u.datumHash == null &&
        u.scriptRef == null &&
        Object.keys(u.assets).every((unit) => unit === "lovelace"),
    );
    if (value === undefined)
      throw new Error("No ordinary wallet funding input");
    return value;
  };
  const rootUnit = toUnit(
    contracts.stateQueue.policyId,
    SDK.STATE_QUEUE_ROOT_ASSET_NAME,
  );
  // The SDK prices the bond from the compiled deployment profile and refuses
  // any other network, so a local-devnet-testing build passes Custom here.
  const bond = SDK.getProtocolParameters(
    SELECTED_DEPLOYMENT_PROFILE.network,
  ).required_bond;
  // Funds; reference scripts are at the manifest's address, not this wallet's.
  const publisher = deployment.publisherLucid;
  const activeUnit = toUnit(
    contracts.activeOperators.policyId,
    SDK.ACTIVE_OPERATOR_NODE_ASSET_NAME_PREFIX + operatorVkey,
  );
  let active: UTxO;
  const schedulerUnit = toUnit(
    contracts.scheduler.policyId,
    SDK.SCHEDULER_ASSET_NAME,
  );
  /** Whether the operator's active node is currently published. A confirmed
   * slashing correction spends it, so a resumed journey must look again. */
  const operatorActive = async () =>
    (
      await lucid.utxosAtWithUnit(
        contracts.activeOperators.spendingScriptAddress,
        activeUnit,
      )
    ).length === 1;
  const onboardOperator = async () => {
    onStage("operator registration");
    const fund =
      sharedScheduler &&
      publisherOperatorFunding({ publisher, operator: address, onStage });
    await operatorLifecycleStep(
      registerOperatorProgram(
        lucid,
        contracts,
        bond,
        publisher,
        deployment.manifest.referenceScriptDeployAddress,
      ),
      fund,
    );
    const activeBeforeActivation = await lucid.utxosAtWithUnit(
      contracts.activeOperators.spendingScriptAddress,
      activeUnit,
    );
    if (activeBeforeActivation.length === 0) {
      const registrations = await Promise.all(
        (
          await lucid.utxosAt(
            contracts.registeredOperators.spendingScriptAddress,
          )
        ).map((utxo) =>
          Effect.runPromise(SDK.getLinkedListNodeViewFromUTxO(utxo)),
        ),
      );
      const matching = registrations.filter(
        (node) =>
          node.key !== "Empty" &&
          Data.castFrom(node.data, SDK.RegisteredOperatorDatum).operator ===
            operatorVkey,
      );
      if (matching.length !== 1 || matching[0]!.key === "Empty")
        throw new Error(
          "Expected one registered activation time for the journey operator",
        );
      const activeRoot = await one(
        contracts.activeOperators.spendingScriptAddress,
        toUnit(
          contracts.activeOperators.policyId,
          SDK.ACTIVE_OPERATORS_ROOT_ASSET_NAME,
        ),
      );
      const immediateActivation = canActivateRegisteredOperatorImmediately(
        {
          utxo: activeRoot,
          datum: await Effect.runPromise(
            SDK.getLinkedListNodeViewFromUTxO(activeRoot),
          ),
        },
        matching[0]!,
        contracts.activeOperators,
      );
      if (!immediateActivation) {
        const activationTime = Number(BigInt(`0x${matching[0]!.key.Key.key}`));
        await chain.awaitLedgerTime(activationTime + 1);
      }
    }
    onStage("operator activation");
    await operatorLifecycleStep(
      activateOperatorProgram(
        lucid,
        contracts,
        bond,
        publisher,
        deployment.manifest.referenceScriptDeployAddress,
      ),
      fund,
    );
    active = await one(
      contracts.activeOperators.spendingScriptAddress,
      activeUnit,
    );
    await appointScheduler();
  };
  const appointScheduler = async (): Promise<void> => {
    const scheduler = await one(
      contracts.scheduler.spendingScriptAddress,
      schedulerUnit,
    );
    const schedulerDatum = Data.from(scheduler.datum!, SDK.SchedulerDatum);
    if (schedulerDatum !== "NoActiveOperators" && sharedScheduler !== undefined)
      return awaitSharedSchedulerShift({
        ...{ lucid, contracts, chain, operatorVkey, schedulerUnit, onStage },
        work: sharedScheduler,
        schedulerSpendingScriptRef: reference("schedulerSpend"),
      });
    if (schedulerDatum !== "NoActiveOperators") {
      if (schedulerDatum.ActiveOperator.operator !== operatorVkey)
        throw new Error(
          "A different operator owns the current scheduler appointment",
        );
      await chain.awaitLedgerTime(
        Number(schedulerDatum.ActiveOperator.start_time) + 1,
      );
      return;
    }
    const registeredRoot = await one(
      contracts.registeredOperators.spendingScriptAddress,
      toUnit(
        contracts.registeredOperators.policyId,
        SDK.REGISTERED_OPERATORS_ROOT_ASSET_NAME,
      ),
    );
    await awaitFreshTip();
    const schedulerStart = BigInt(chain.now() + 39_999);
    const appointedDatum = Data.to(
      {
        ActiveOperator: { operator: operatorVkey, start_time: schedulerStart },
      },
      SDK.SchedulerDatum,
    );
    onStage("scheduler appointment");
    const appointment = await lucid
      .newTx()
      .collectFrom([await plain()])
      .collectFrom([scheduler], (ctx) =>
        Data.to(
          {
            scheduler_input_index: SDK.requireInputIndex(
              ctx,
              scheduler,
              "scheduler appointment",
            ),
            scheduler_output_index: SDK.requireUniqueOutputIndex(
              ctx.outputs,
              (output) =>
                output.address === contracts.scheduler.spendingScriptAddress &&
                output.assets[schedulerUnit] === 1n,
              "appointed scheduler",
            ),
            advancing_approach: {
              AppointFirstOperator: {
                new_shifts_operator_node_ref_input_index:
                  SDK.requireReferenceInputIndex(
                    ctx,
                    active,
                    "active operator",
                  ),
                registered_element_ref_input_index:
                  SDK.requireReferenceInputIndex(
                    ctx,
                    registeredRoot,
                    "registered root",
                  ),
              },
            },
          },
          SDK.SchedulerSpendRedeemer,
        ),
      )
      .readFrom([active, registeredRoot, reference("schedulerSpend")])
      .pay.ToContract(
        contracts.scheduler.spendingScriptAddress,
        { kind: "inline", value: appointedDatum },
        scheduler.assets,
      )
      .validFrom(chain.now() - 60_000)
      .validTo(Number(schedulerStart + 1n))
      .complete({ localUPLCEval: true });
    const appointmentSigned = await appointment.sign.withWallet().complete();
    const appointmentHash = await appointmentSigned.submit();
    try {
      await awaitLandedOrExpired({
        label: "scheduler appointment",
        txHash: appointmentHash,
        expiryMs: Number(schedulerStart) + 1,
        landed: outputLanded(appointmentHash),
      });
    } catch (error) {
      if (!(error instanceof PublishedTransactionExpiredError)) throw error;
      onStage("scheduler appointment expired unminted; reappointing");
      return appointScheduler();
    }
    await chain.awaitLedgerTime(Number(schedulerStart) + 1);
  };
  const commit = async (
    block: Pick<PublishedWatcherBlock, "header" | "headerHash">,
    anchor: UTxO,
    head?: UTxO,
    onSigned?: (transaction: {
      txHash: string;
      signedCbor: string;
    }) => Promise<void>,
  ) => {
    onStage(`header commit ${block.headerHash}`);
    const confirmed = await one(
      contracts.stateQueue.spendingScriptAddress,
      rootUnit,
    );
    const activeInput = await one(
      contracts.activeOperators.spendingScriptAddress,
      activeUnit,
    );
    const hub = await one(
      contracts.hubOracle.spendingScriptAddress,
      toUnit(contracts.hubOracle.policyId, SDK.HUB_ORACLE_ASSET_NAME),
    );
    const lock = await one(
      contracts.correctionLock.spendingScriptAddress,
      toUnit(contracts.hubOracle.policyId, SDK.CORRECTION_LOCK_ASSET_NAME),
    );
    if (
      lock.datum == null ||
      Data.from(lock.datum, SDK.CorrectionLockDatum) !== "Idle"
    )
      throw new Error("Cannot commit while correction lock is held");
    await awaitFreshTip();
    const continuedDatum = await continuedActiveOperatorDatum(
      activeInput,
      block.header.endTime +
        BigInt(MIDGARD_CONSENSUS_PROFILE.limits.blockMaturityMs),
    );
    const committeeContracts = SDK.requireCommitteeMidgardValidators(contracts);
    const daParamsUtxo = await one(
      committeeContracts.daParamsGovernor.spendingScriptAddress,
      SDK.daParamsUnit(committeeContracts.daParamsGovernor),
    );
    const daBondPoolUtxo = await one(
      committeeContracts.daBondPool.spendingScriptAddress,
      SDK.daBondPoolUnit(committeeContracts.daBondPool.policyId),
    );
    const daParamsDatum = Data.from(daParamsUtxo.datum!, SDK.DaParamsDatum);
    const availabilityParameters = availabilityParametersFromManifest(
      deployment.manifest.availabilityChallenge!,
    );
    const availabilityCommitment = SDK.buildDaAvailabilityCommitment({
      deploymentIdentity: contracts.hubOracle.policyId,
      headerHash: block.headerHash,
      payload:
        "payloadEnvelopeCbor" in block &&
        block.payloadEnvelopeCbor instanceof Uint8Array &&
        block.payloadEnvelopeCbor.length > 0
          ? block.payloadEnvelopeCbor
          : new Uint8Array([0x01]),
      responseGeometry: availabilityParameters.response_geometry,
    });
    const daCommitmentHex = SDK.daAvailabilityCommitmentHash(
      availabilityCommitment,
    );
    const message = SDK.daAvailabilityAttestationMessage(
      availabilityCommitment,
    );
    const signaturesHex = await (signDaCommit ?? defaultSignDaCommit)(
      message,
      daParamsDatum.committee,
    );
    const daCommitProof: SDK.DaCommitProof = {
      scheme: "committee-v1",
      daCommitment: Buffer.from(daCommitmentHex, "hex"),
      verifierScriptHash: contracts.daVerifier.withdrawalScriptHash,
      extraRefInputs: [
        { txHash: daParamsUtxo.txHash, outputIndex: daParamsUtxo.outputIndex },
        {
          txHash: daBondPoolUtxo.txHash,
          outputIndex: daBondPoolUtxo.outputIndex,
        },
      ],
      encodeVerifierRedeemer: ({ refInputIndexOf }) =>
        SDK.encodeCommitteeDaVerifierRedeemer({
          headerHash: block.headerHash,
          daCommitmentHex,
          availabilityCommitment,
          daParamsRefInputIndex: refInputIndexOf({
            txHash: daParamsUtxo.txHash,
            outputIndex: daParamsUtxo.outputIndex,
          }),
          poolRefInputIndex: refInputIndexOf({
            txHash: daBondPoolUtxo.txHash,
            outputIndex: daBondPoolUtxo.outputIndex,
          }),
          signaturesHex,
        }),
    };
    const builder = await Effect.runPromise(
      SDK.incompleteEmulatorCommitBlockHeaderTxProgram(
        lucid,
        {
          stateQueueAddress: contracts.stateQueue.spendingScriptAddress,
          stateQueuePolicyId: contracts.stateQueue.policyId,
        },
        {
          anchorUTxO: await Effect.runPromise(
            SDK.utxoToStateQueueUTxO(anchor, contracts.stateQueue.policyId),
          ),
          newHeader: block.header,
          daCommitProof,
          daVerifierScript: contracts.daVerifier.withdrawalScript,
          daVerifierScriptRef: reference("daVerifierWithdraw"),
          daVerifierExtraRefInputs: [daParamsUtxo, daBondPoolUtxo],
          // The on-chain node lovelace floor, which the node's commit pays.
          headerNodeLovelace: SDK.STATE_QUEUE_NODE_MIN_LOVELACE,
          additionalInputs: [await plain()],
          validFrom: BigInt(chain.now() - 60_000),
          validTo: block.header.endTime + 1n,
          schedulerRefInput: await one(
            contracts.scheduler.spendingScriptAddress,
            schedulerUnit,
          ),
          correctionLockRefInput: {
            utxo: lock,
            datum: "Idle",
            assetName: SDK.CORRECTION_LOCK_ASSET_NAME,
          },
          ...(anchor.txHash === confirmed.txHash &&
          anchor.outputIndex === confirmed.outputIndex
            ? {}
            : {
                confirmedStateRefInput: confirmed,
                ...(head === undefined ||
                (head.txHash === anchor.txHash &&
                  head.outputIndex === anchor.outputIndex)
                  ? {}
                  : { headStateQueueNodeRefInput: head }),
              }),
          additionalRefInputs: [
            hub,
            reference("stateQueueSpend"),
            reference("stateQueueMint"),
            reference("activeOperatorsSpend"),
          ],
          activeOperatorInput: activeInput,
          activeOperatorSpendRedeemer: (ctx) =>
            Data.to(
              {
                UpdateBondHoldNewState: {
                  active_operator: operatorVkey,
                  active_node_input_index: SDK.requireInputIndex(
                    ctx,
                    activeInput,
                    "active node",
                  ),
                  active_node_output_index: SDK.requireUniqueOutputIndex(
                    ctx.outputs,
                    (output) =>
                      output.address ===
                        contracts.activeOperators.spendingScriptAddress &&
                      output.assets[activeUnit] === 1n,
                    "continued active node",
                  ),
                  hub_oracle_ref_input_index: SDK.requireReferenceInputIndex(
                    ctx,
                    hub,
                    "hub reference",
                  ),
                  state_queue_redeemer_index: SDK.requireMintRedeemerIndex(
                    ctx,
                    contracts.stateQueue.policyId,
                    "state queue mint",
                  ),
                },
              },
              SDK.ActiveOperatorSpendRedeemer,
            ),
          activeOperatorSpendingScript:
            contracts.activeOperators.spendingScript,
          continuedActiveOperatorOutput: {
            address: contracts.activeOperators.spendingScriptAddress,
            datum: continuedDatum,
            assets: activeInput.assets,
          },
          stateQueueSpendingScript: contracts.stateQueue.spendingScript,
          stateQueueMintingScript: contracts.stateQueue.mintingScript,
          yieldWitness: {
            referenceInput: reference("stateQueueCommitWithdraw"),
            script: contracts.stateQueue.yields.commit.withdrawalScript,
          },
        },
      ),
    );
    const unsigned = await builder.complete({ localUPLCEval: true });
    const signed = await unsigned.sign.withWallet().complete();
    const signedCbor = signed.toCBOR();
    const txHash = CML.hash_transaction(
      CML.Transaction.from_cbor_hex(signedCbor).body(),
    ).to_hex();
    await onSigned?.({ txHash, signedCbor });
    let submittedHash: string;
    try {
      submittedHash = await signed.submit();
    } catch (cause) {
      // Refused past its bound (the block's end passed while it was built).
      if (isLateSubmission(cause))
        throw new PublishedTransactionExpiredError(
          `header commit ${block.headerHash}`,
          txHash,
          Number(block.header.endTime) + 1,
        );
      if (!isUnansweredSubmission(cause))
        throw new PublishedTransactionSubmissionError(txHash, cause);
      // The node may hold it; only its landing or expiry settles the attempt.
      onStage(
        `header commit ${block.headerHash} submission unanswered; awaiting ${txHash}`,
      );
      submittedHash = txHash;
    }
    if (submittedHash !== txHash)
      throw new Error(
        "Submitted header hash differs from its signed transaction",
      );
    const headerUnit = toUnit(
      contracts.stateQueue.policyId,
      SDK.STATE_QUEUE_NODE_ASSET_NAME_PREFIX + block.headerHash,
    );
    await awaitLandedOrExpired({
      label: `header commit ${block.headerHash}`,
      txHash,
      expiryMs: Number(block.header.endTime) + 1,
      landed: async () =>
        (
          await lucid.utxosAtWithUnit(
            contracts.stateQueue.spendingScriptAddress,
            headerUnit,
          )
        ).length === 1,
    });
    return txHash;
  };
  const attest = async (
    block: PublishedWatcherBlock,
    { submitted = [], reconcileSubmitted }: PublishedDaAttestOptions = {},
  ): Promise<PublishedDaAttestationOutcome> => {
    const records: PublishedDaTransactionRecord[] = [...submitted];
    const stateQueueUnit = toUnit(
      contracts.stateQueue.policyId,
      SDK.STATE_QUEUE_NODE_ASSET_NAME_PREFIX + block.headerHash,
    );
    const targetOutputs = async () => {
      const outputs = await lucid.utxosAtWithUnit(
        contracts.stateQueue.spendingScriptAddress,
        stateQueueUnit,
      );
      if (outputs.length > 1)
        throw new Error(`Ambiguous published state: ${stateQueueUnit}`);
      return outputs;
    };
    const reconcile = async (): Promise<PublishedDaTargetCorrection> => {
      if (
        readHeaderConsumptions === undefined ||
        readConfirmedTransaction === undefined
      )
        throw new Error(
          `Expected one actual published state: ${stateQueueUnit}`,
        );
      onStage(`DA target ${block.headerHash} consumed; reconciling correction`);
      const deadline = chain.now() + CONSUMPTION_INDEX_GRACE_MS;
      let consumptions = await readHeaderConsumptions(stateQueueUnit);
      while (consumptions.length === 0 && chain.now() <= deadline) {
        await chain.delaySlots(1);
        consumptions = await readHeaderConsumptions(stateQueueUnit);
      }
      return reconcilePublishedDaTargetConsumption({
        headerHash: block.headerHash,
        stateQueueAddress: contracts.stateQueue.spendingScriptAddress,
        stateQueuePolicyId: contracts.stateQueue.policyId,
        fraudProofPolicyId: contracts.fraudProof.policyId,
        consumptions,
        attestationOutputs: [],
        submitted: records,
        readConfirmedTransaction,
      });
    };
    if (submitted.length > 0) {
      if (reconcileSubmitted === undefined)
        throw new Error(
          "Retained DA attempts require exact signed transaction reconciliation",
        );
      for (const record of submitted) await reconcileSubmitted(record);
    }
    const [output] = await targetOutputs();
    if (output === undefined) return reconcile();
    // Under pre-commit DA, CommitBlockHeader already attached da_commitment.
    return { kind: "attested", txHash: output.txHash };
  };
  const defaultSignDaCommit = (
    message: Uint8Array,
    committee: SDK.DaParamsDatum["committee"],
  ): string =>
    daLocalSigners(requireDaSignerConfig(daSignerConfig))
      .map((signer) => {
        const signerIndex = committeeSignerIndex(
          committee,
          signer.verificationKeyHex,
        );
        if (signerIndex === null)
          throw new Error(
            "Fixture signer is absent from the deployed DA committee",
          );
        return { signerIndex, signatureHex: signer.sign(message) };
      })
      .sort((a, b) => a.signerIndex - b.signerIndex)
      .map(
        ({ signerIndex, signatureHex }) =>
          signerIndex.toString(16).padStart(2, "0") + signatureHex,
      )
      .join("");
  return {
    address,
    operatorVkey,
    operatorActive,
    onboardOperator,
    signDaCommit: defaultSignDaCommit,
    commit,
    attest,
    awaitConfirmed,
  };
};
