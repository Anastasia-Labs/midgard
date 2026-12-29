import {
  CORRECTION_LOCK_ASSET_NAME,
  DaVerifierRedeemer,
  getHeaderFromStateQueueDatum,
  hashBlockHeader,
  Header,
  type MidgardValidators,
  SchedulerDatum,
  SchedulerSpendRedeemer,
} from "@al-ft/midgard-sdk/core";
import {
  incompleteEmulatorCommitBlockHeaderTxProgram,
  utxoToStateQueueUTxO,
} from "@al-ft/midgard-sdk/state-queue";
import { Data, type UTxO } from "@lucid-evolution/lucid";
import { Effect } from "effect";
import { expect } from "vitest";

import { ledgerOrderedIndex } from "./catalogue.js";
import {
  firstWalletUtxo,
  requireUtxoWithUnit,
  runEmulatorLifecycleStage,
} from "./emulator-context.js";
import { SCHEDULER_APPOINTMENT_OUTPUT_INDEX } from "./header-fixtures.js";
import { findStateQueueYieldReferenceScript } from "./reference-scripts.js";
import {
  registerStateQueueYieldRewardAccounts,
  type SetupContracts,
  type SetupLucid,
  type SetupUnits,
} from "./setup-tx.setup-units.js";

/**
 * Transaction 3: appoint the activated operator as the scheduler's first
 * shift, returning the appointed scheduler UTxO.
 */
export const submitSchedulerAppointmentTx = async ({
  lucid,
  contracts,
  header,
  units,
  schedulerUtxo,
  activeOperatorNode,
  registeredOperatorsRoot,
}: {
  readonly lucid: SetupLucid;
  readonly contracts: MidgardValidators;
  readonly header: Header;
  readonly units: SetupUnits;
  readonly schedulerUtxo: UTxO;
  readonly activeOperatorNode: UTxO;
  readonly registeredOperatorsRoot: UTxO;
}): Promise<UTxO> => {
  const schedulerAppointmentFeeInput = await firstWalletUtxo(
    lucid,
    "scheduler appointment fee input",
  );
  const appointmentInputs = [schedulerAppointmentFeeInput, schedulerUtxo];
  const appointmentRefs = [activeOperatorNode, registeredOperatorsRoot];
  const schedulerAppointmentRedeemer: SchedulerSpendRedeemer = {
    scheduler_input_index: ledgerOrderedIndex(
      appointmentInputs,
      schedulerUtxo,
      "scheduler appointment input",
    ),
    scheduler_output_index: SCHEDULER_APPOINTMENT_OUTPUT_INDEX.scheduler,
    advancing_approach: {
      AppointFirstOperator: {
        new_shifts_operator_node_ref_input_index: ledgerOrderedIndex(
          appointmentRefs,
          activeOperatorNode,
          "active-operator node appointment reference input",
        ),
        registered_element_ref_input_index: ledgerOrderedIndex(
          appointmentRefs,
          registeredOperatorsRoot,
          "registered-operators root appointment reference input",
        ),
      },
    },
  };
  const appointmentUnsigned = await runEmulatorLifecycleStage(
    "setup.operator-appointment.complete",
    () =>
      lucid
        .newTx()
        .collectFrom([schedulerAppointmentFeeInput])
        .collectFrom(
          [schedulerUtxo],
          Data.to(schedulerAppointmentRedeemer, SchedulerSpendRedeemer),
        )
        .readFrom(appointmentRefs)
        .pay.ToContract(
          contracts.scheduler.spendingScriptAddress,
          {
            kind: "inline",
            value: Data.to(
              {
                ActiveOperator: {
                  operator: header.operatorVkey,
                  start_time: header.startTime,
                },
              },
              SchedulerDatum,
            ),
          },
          schedulerUtxo.assets,
        )
        .attach.Script(contracts.scheduler.spendingScript)
        .validFrom(
          Math.max(0, lucid.slotToUnixTime(lucid.currentSlot()) - 60_000),
        )
        .validTo(Number(header.startTime + 1n))
        .complete({ localUPLCEval: true }),
  );
  const appointmentSigned = await appointmentUnsigned.sign
    .withWallet()
    .complete();
  await runEmulatorLifecycleStage("setup.operator-appointment", async () =>
    lucid.awaitTx(await appointmentSigned.submit()),
  );

  const appointedSchedulerUtxo = await requireUtxoWithUnit(
    lucid,
    contracts.scheduler.spendingScriptAddress,
    units.scheduler,
    "scheduler after the appointment transaction",
  );
  expect(Data.from(appointedSchedulerUtxo.datum!, SchedulerDatum)).toEqual({
    ActiveOperator: {
      operator: header.operatorVkey,
      start_time: header.startTime,
    },
  });
  return appointedSchedulerUtxo;
};

/**
 * Lower bound of a header commit's validity range: 60 s before the header
 * start. The upper bound is the block_time (default `header.endTime`) + 1.
 */
export const headerCommitValidFrom = (header: Header): bigint =>
  header.startTime - 60_000n;

/**
 * Transaction 4: commit the (fraudulent) header onto the state queue behind
 * the root, authenticating the operator via its active-operator reference input.
 */
export const submitHeaderCommitTx = async ({
  lucid,
  contracts,
  header,
  headerHash,
  units,
  correctionLockUtxo,
  stateQueueRootUtxo,
  appointedSchedulerUtxo,
  activeOperatorNode,
  blockTime = header.endTime,
}: {
  readonly lucid: SetupLucid;
  readonly contracts: SetupContracts;
  readonly header: Header;
  readonly headerHash: string;
  readonly units: SetupUnits;
  readonly correctionLockUtxo: UTxO;
  readonly stateQueueRootUtxo: UTxO;
  readonly appointedSchedulerUtxo: UTxO;
  readonly activeOperatorNode: UTxO;
  /** The commit’s inclusive upper bound, recorded in the state-queue node. */
  readonly blockTime?: bigint;
}): Promise<{
  readonly fraudulentBlockUtxo: UTxO;
  readonly continuedActiveOperatorNode: UTxO;
}> => {
  await registerStateQueueYieldRewardAccounts(lucid, contracts);
  const commitYieldReference = await findStateQueueYieldReferenceScript({
    lucid,
    contracts,
    arm: "commit",
  });
  const stateQueueRoot = await Effect.runPromise(
    utxoToStateQueueUTxO(stateQueueRootUtxo, contracts.stateQueue.policyId),
  );
  const commitFeeInput = await firstWalletUtxo(lucid, "commit fee input");
  const commitValidFrom = headerCommitValidFrom(header);
  const commitValidTo = blockTime + 1n;
  const computedHeaderHash = Effect.runSync(hashBlockHeader(header));
  const resolvedDaProof: Awaited<
    ReturnType<NonNullable<SetupContracts["daCommitProofFactory"]>>
  > =
    contracts.daCommitProofFactory !== undefined
      ? await contracts.daCommitProofFactory(computedHeaderHash, blockTime)
      : (() => {
          const daCommitment = Buffer.alloc(40, 0x01);
          return {
            daCommitProof: {
              scheme: "celestia-v1" as const,
              daCommitment,
              verifierScriptHash: contracts.daVerifier.withdrawalScriptHash,
              extraRefInputs: [],
              encodeVerifierRedeemer: () =>
                Data.to(
                  {
                    header_hash: computedHeaderHash,
                    da_commitment: daCommitment.toString("hex"),
                    proof: 0n,
                  },
                  DaVerifierRedeemer,
                ),
            },
          };
        })();
  const commitTx = await Effect.runPromise(
    incompleteEmulatorCommitBlockHeaderTxProgram(
      lucid,
      {
        stateQueueAddress: contracts.stateQueue.spendingScriptAddress,
        stateQueuePolicyId: contracts.stateQueue.policyId,
      },
      {
        anchorUTxO: stateQueueRoot,
        newHeader: header,
        additionalInputs: [commitFeeInput],
        validFrom: commitValidFrom,
        validTo: commitValidTo,
        protocolParamsPolicyId: contracts.protocolParams.policyId,
        schedulerRefInput: appointedSchedulerUtxo,
        correctionLockRefInput: {
          utxo: correctionLockUtxo,
          datum: "Idle",
          assetName: CORRECTION_LOCK_ASSET_NAME,
        },
        additionalRefInputs: [
          ...(contracts.operatorLifecycleReferenceScripts?.initial ?? [])
            .filter((r) => r.name === "state-queue minting")
            .map((r) => r.utxo),
        ],
        activeOperatorRefInput: activeOperatorNode,
        stateQueueSpendingScript: contracts.stateQueue.spendingScript,
        stateQueueMintingScript: contracts.stateQueue.mintingScript,
        yieldWitness: {
          referenceInput: commitYieldReference,
          script: contracts.stateQueue.yields.commit.withdrawalScript,
        },
        daCommitProof: resolvedDaProof.daCommitProof,
        daVerifierScript: contracts.daVerifier.withdrawalScript,
        ...(resolvedDaProof.daVerifierScriptRef === undefined
          ? {}
          : { daVerifierScriptRef: resolvedDaProof.daVerifierScriptRef }),
        ...(resolvedDaProof.daVerifierExtraRefInputs === undefined
          ? {}
          : {
              daVerifierExtraRefInputs:
                resolvedDaProof.daVerifierExtraRefInputs,
            }),
      },
    ),
  );
  const commitUnsigned = await runEmulatorLifecycleStage(
    "setup.header-commit.complete",
    () => commitTx.complete({ localUPLCEval: true }),
  );
  const commitSigned = await commitUnsigned.sign.withWallet().complete();
  await runEmulatorLifecycleStage("setup.header-commit", async () =>
    lucid.awaitTx(await commitSigned.submit()),
  );

  const fraudulentBlockUtxo = await requireUtxoWithUnit(
    lucid,
    contracts.stateQueue.spendingScriptAddress,
    units.stateQueueBlock,
    "committed block after the header commit",
  );
  const continuedRootUtxo = await requireUtxoWithUnit(
    lucid,
    contracts.stateQueue.spendingScriptAddress,
    units.stateQueueRoot,
    "state-queue root after the header commit",
  );
  const committedBlock = await Effect.runPromise(
    utxoToStateQueueUTxO(fraudulentBlockUtxo, contracts.stateQueue.policyId),
  );
  const committedHeader = await Effect.runPromise(
    getHeaderFromStateQueueDatum(committedBlock.datum),
  );
  expect(committedHeader.transactionsRoot).toBe(header.transactionsRoot);
  const continuedRoot = await Effect.runPromise(
    utxoToStateQueueUTxO(continuedRootUtxo, contracts.stateQueue.policyId),
  );
  expect(continuedRoot.datum.next).toEqual({
    Key: {
      key:
        stateQueueRoot.datum.key === "Empty"
          ? headerHash
          : header.prevHeaderHash,
    },
  });
  return {
    fraudulentBlockUtxo,
    continuedActiveOperatorNode: activeOperatorNode,
  };
};
