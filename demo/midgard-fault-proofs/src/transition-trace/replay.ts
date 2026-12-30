import { setImmediate } from "node:timers/promises";

import {
  decodeMidgardFieldPreimage,
  decodeMidgardForcedTxFullFromCanonicalCbor,
  decodeMidgardNativeTxCanonical,
  decodeMidgardNativeTxFullFromCanonicalCbor,
  encodeMidgardSpendInputItem,
  midgardNativeTxFieldPreimages,
  traceMidgardLedgerOutputScan,
} from "@al-ft/midgard-core";
import { plutusConstrFieldCbor } from "@al-ft/midgard-core/plutus-data-cbor";
import { headerEventCount } from "@al-ft/midgard-sdk/core";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKFraudProof from "@al-ft/midgard-sdk/fraud-proof";
import * as SDKUsers from "@al-ft/midgard-sdk/users";
import { deriveCanonicalOriginalDepositTransitionEffect } from "@al-ft/midgard-validation/transition-effect";
import { Data, type Network } from "@lucid-evolution/lucid";

import { nativeEventRootsMatch } from "../event-ledger.ledger.js";
import type { Ledger } from "../ledger-store/index.js";
import { transactionHasNonCanonicalMintItem } from "../mint-item-non-canonical/replay.js";
import { transactionVerified } from "../transaction-diagnosis.js";
import { replayPrerequisiteFailure } from "../workflow/replay-prerequisite.js";
import { canonicalNativeOutput } from "./detect.authenticated-l2-transaction-source.js";
import type { TransitionTraceDetectionEvidence } from "./detect.detect-count-faults.js";
import { detectTransitionTraceFaults } from "./detect.js";
import { canonicalNativeSpendInput } from "./detect.mpf-proof-from-witness.js";
import { TransitionTraceChallengerError } from "./errors.js";
import {
  reopenTransitionDeposit,
  type TransitionDepositOpening,
} from "./history-opening.js";
import { createTransitionTraceLedgerReplay } from "./ledger-replay.js";
import {
  eventKeyFingerprint,
  type SourceEventRecord,
  type TransitionTraceReconstruction,
} from "./reconstruct.transition-trace-reconstruction.js";

/** Exact L1 event preimages; the installed caller must admit their raw snapshot
 * before invoking this pure replay builder. This type grants no replay authority. */
export type TransitionTraceDepositPreimage = Readonly<{
  history: TransitionDepositOpening;
}>;

/** The output owed by the raw L1 opening, including the original assets
 * and the committed datum bytes even when a typed round-trip loses map keys. */
export const projectTransitionDeposit = ({
  history,
  depositPolicyId,
  network,
  source,
  headerHash,
}: {
  history: TransitionDepositOpening;
  depositPolicyId: string;
  network: Network;
  source: Extract<SourceEventRecord, { phase: "Deposit" }>;
  headerHash: string;
}) => {
  let opened: ReturnType<typeof reopenTransitionDeposit>;
  try {
    opened = reopenTransitionDeposit(history, depositPolicyId, {
      ...source.entry,
      valueCbor: source.entry.valueBytes.toString("hex"),
    });
  } catch {
    throw replayPrerequisiteFailure(
      headerHash,
      source.eventKey,
      "matching_source_origin",
    );
  }
  const originalAssets = Object.fromEntries(
    [...opened.opening.original_assets].flatMap(([policy, names]) =>
      [...names].map(([name, quantity]) => [
        policy === "" ? "lovelace" : policy + name,
        quantity,
      ]),
    ),
  );
  const info = source.entry.value;
  const effect = deriveCanonicalOriginalDepositTransitionEffect({
    configuredNetwork: network,
    eventId: source.entry.key,
    l2NetworkId: info.l2_network_id,
    l2Address: info.l2_address,
    l2DatumCbor:
      info.l2_datum === null
        ? null
        : Buffer.from(plutusConstrFieldCbor(opened.infoCbor, [2, 0]), "hex"),
    originalAssets,
  });
  const op = effect.operations[0];
  if (op?.type !== "insert" || effect.operations.length !== 1)
    throw new Error("Transition deposit projection is not one insert");
  return op;
};

const malformedFields = (tx: Buffer): boolean =>
  midgardNativeTxFieldPreimages(decodeMidgardNativeTxCanonical(tx)).some(
    (preimage, fieldIndex) =>
      SDKFraudProof.isCommittedFieldShapeViolation({
        fieldIndex,
        verdict: SDKFraudProof.midgardCommittedFieldShapeVerdict(
          fieldIndex,
          preimage,
        ),
      }),
  ) || transactionHasNonCanonicalMintItem(tx);

const invalidOutput = (output: Buffer): boolean =>
  traceMidgardLedgerOutputScan(output).refusal !== null;

/** After structural and L1 coverage checks, a normal transaction-only block
 * requires proof material only when the authenticated ledger walk diverges.
 * A refusal or an unsupported event leaves the full witness route intact. */
export const matchingNormalTransitions = async (
  current: TransitionTraceReconstruction,
  predecessor: Ledger,
): Promise<boolean> => {
  if (
    current.transactions.length === 0 ||
    current.sourceEvents.length !== current.transactions.length ||
    current.transactions.length !== current.transitionTrace.length ||
    current.transactions.some((entry) => entry.validity !== "TxIsValid") ||
    headerEventCount(current.header) !== BigInt(current.transitionTrace.length)
  )
    return false;
  if (!(await nativeEventRootsMatch(current, predecessor))) return false;
  let lastYieldMs = performance.now();
  for (const entry of current.transactions) {
    if (transactionVerified(current, entry.txId)) continue;
    if (performance.now() - lastYieldMs >= 8) {
      await setImmediate();
      lastYieldMs = performance.now();
    }
    if (malformedFields(entry.fullTransactionCbor)) return false;
    // The retained transaction produced the authenticated compact. Only
    // exact canonical items reassemble its original committed fields.
    try {
      for (const spend of decodeMidgardFieldPreimage(entry.spendInputsPreimage))
        canonicalNativeSpendInput(spend, "transaction input");
      for (const output of decodeMidgardFieldPreimage(entry.outputsPreimage))
        if (
          invalidOutput(output) ||
          !canonicalNativeOutput(output, "transaction output").equals(output)
        )
          return false;
    } catch (cause) {
      if (cause instanceof TransitionTraceChallengerError) return false;
      throw cause;
    }
  }
  return true;
};

/** Derives witnesses from the predecessor ledger and retained source
 * bytes. Stops at the first false transition: later operator pre-roots no longer
 * describe the locally replayed ledger. No caller-supplied verdict or MPF proof
 * participates in this derivation. */
export const deriveTransitionTraceReplayEvidence = async ({
  current,
  predecessor,
  deposits,
  network,
  depositPolicyId,
}: {
  current: TransitionTraceReconstruction;
  predecessor: Ledger;
  deposits: readonly TransitionTraceDepositPreimage[];
  network: Network;
  depositPolicyId: string;
}): Promise<TransitionTraceDetectionEvidence> => {
  const ledger = await createTransitionTraceLedgerReplay({
    ledger: predecessor,
    expectedRoot: current.header.prevUtxosRoot,
  });
  const l2: NonNullable<
    TransitionTraceDetectionEvidence["l2TransactionTransitions"]
  >[number][] = [];
  const withdrawal: NonNullable<
    TransitionTraceDetectionEvidence["withdrawalTransitions"]
  >[number][] = [];
  const deposit: NonNullable<
    TransitionTraceDetectionEvidence["depositTransitions"]
  >[number][] = [];
  const evidence = {
    l2TransactionTransitions: l2,
    withdrawalTransitions: withdrawal,
    depositTransitions: deposit,
  };
  // Structural faults already have complete authenticated evidence in the block.
  if ((await detectTransitionTraceFaults(current)).some((d) => d.buildable))
    return evidence;
  let depositIds: readonly string[] | undefined;
  // The structural checks above do not depend on a mutation witness. A
  // locally derived ledger witness can only expose a false transition at
  // the first mismatching post-root. Verify that prefix there, never again
  // before each subsequent step.
  let lastYieldMs = performance.now();
  for (const { key: index, value: step } of current.transitionTrace) {
    if (performance.now() - lastYieldMs >= 8) {
      await setImmediate();
      lastYieldMs = performance.now();
    }
    if (step.pre_utxos_root !== ledger.root())
      throw new Error(
        "Transition replay cannot open the selected operator pre-root",
      );
    const source = current.sourceEventsByFingerprint.get(
      eventKeyFingerprint(step.event_key),
    );
    if (source === undefined)
      throw new Error("Transition replay source is absent");
    if (
      source.phase === "L2Transaction" &&
      source.entry.validity !== "TxIsValid"
    )
      throw replayPrerequisiteFailure(
        current.headerHash,
        step.event_key,
        "representable_validity_flag",
      );
    if (
      source.phase === "L2Transaction" ||
      source.phase === "ForcedTransaction"
    ) {
      if (
        source.phase === "L2Transaction" &&
        malformedFields(source.entry.fullTransactionCbor)
      )
        throw replayPrerequisiteFailure(
          current.headerHash,
          step.event_key,
          "representable_field_shape",
        );
      const valid =
        source.phase === "L2Transaction"
          ? source.entry.validity === "TxIsValid"
          : source.entry.value.verdict === "ForcedTxValid";
      if (valid) {
        const full =
          source.phase === "ForcedTransaction"
            ? decodeMidgardForcedTxFullFromCanonicalCbor(
                source.entry.fullTransactionCbor,
              )
            : decodeMidgardNativeTxFullFromCanonicalCbor(
                source.entry.fullTransactionCbor,
              );
        const outputs = decodeMidgardFieldPreimage(
          full.body.outputsPreimageCbor,
        );
        // An output the ledger-output scan refuses has no ledger descriptor;
        // the output canonicality finding at this event proves it.
        if (outputs.some(invalidOutput))
          throw replayPrerequisiteFailure(
            current.headerHash,
            step.event_key,
            "representable_field_shape",
          );
        const spentUtxos: SDKFraudProof.LedgerDeleteWitness[] = [];
        const producedUtxos: SDKFraudProof.LedgerInsertWitness[] = [];
        for (const key of decodeMidgardFieldPreimage(
          full.body.spendInputsPreimageCbor,
        )) {
          if (!(await ledger.has(key)))
            throw replayPrerequisiteFailure(
              current.headerHash,
              step.event_key,
              "present_spend_input",
            );
          spentUtxos.push(await ledger.delete(key));
        }
        const txId =
          source.phase === "L2Transaction"
            ? source.entry.txId
            : source.entry.value.tx_id;
        for (const [outputIndex, output] of outputs.entries())
          producedUtxos.push(
            await ledger.insert(
              encodeMidgardSpendInputItem({
                txId: Buffer.from(txId, "hex"),
                outputIndex,
              }),
              output,
            ),
          );
        l2.push({ stepIndex: index, spentUtxos, producedUtxos });
      }
    } else if (source.phase === "Withdrawal") {
      if (source.entry.value.validity === "WithdrawalIsValid") {
        const id = source.entry.value.body.l2_outref;
        const key = encodeMidgardSpendInputItem({
          txId: Buffer.from(id.transactionId, "hex"),
          outputIndex: Number(id.outputIndex),
        });
        // A payable claim on an output the replayed ledger no longer holds has
        // no delete witness; a direct withdrawal finding must cover the event.
        if (!(await ledger.has(key)))
          throw replayPrerequisiteFailure(
            current.headerHash,
            step.event_key,
            "present_spend_input",
          );
        withdrawal.push({
          stepIndex: index,
          spentUtxo: await ledger.delete(key),
        });
      }
    } else {
      depositIds ??= deposits.map(({ history }) =>
        Data.to(
          Data.from(history.commitmentCbor, SDKUsers.EventHistoryCommitment)
            .event_id,
          SDK.OutputReference,
        ),
      );
      const id = Data.to(source.entry.key, SDK.OutputReference);
      const selected = deposits.filter((_, at) => depositIds![at] === id);
      if (selected.length > 1)
        throw new Error(
          "Transition replay captured ambiguous deposit event preimages",
        );
      // Decision 0007: a committed deposit with no authentic L1 origin is the
      // `fabricatedDeposit` fraud, not a replay abort. Only that family's
      // finding at this leaf discharges the prerequisite. L1 history Orders,
      // authenticated gaps and previously captured commitments decide authority;
      // a consumed pointer alone is never evidence of a fabricated event.
      if (selected.length === 0)
        throw replayPrerequisiteFailure(
          current.headerHash,
          step.event_key,
          "present_source_origin",
        );
      const { history } = selected[0]!;
      const op = projectTransitionDeposit({
        history,
        depositPolicyId,
        network,
        source,
        headerHash: current.headerHash,
      });
      // A deposit that re-creates a held output repeats an earlier source
      // event; the finding naming that repeat owns its ledger effect.
      if (await ledger.has(op.outRefCbor))
        throw replayPrerequisiteFailure(
          current.headerHash,
          step.event_key,
          "prior_transition_effect",
        );
      deposit.push({
        stepIndex: index,
        projectedUtxo: await ledger.insert(op.outRefCbor, op.outputCbor),
      });
    }
    if (ledger.root() !== step.post_utxos_root) {
      if (
        !(await detectTransitionTraceFaults(current, evidence)).some(
          (d) => d.buildable,
        )
      )
        throw new Error(
          "Transition root mismatch requires a different authenticated validation dispute",
        );
      return evidence;
    }
  }
  return evidence;
};
