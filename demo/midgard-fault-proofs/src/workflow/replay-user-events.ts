import {
  encodeMidgardSpendInputItem,
  ledgerEd25519SignatureReady,
} from "@al-ft/midgard-core";
import { plutusConstrFieldCbor } from "@al-ft/midgard-core/plutus-data-cbor";
import type { WithdrawalInfo } from "@al-ft/midgard-sdk/core";
import type { DaPayloadEntry } from "@al-ft/midgard-sdk/da";
import { withdrawalContentBytesCbor } from "@al-ft/midgard-sdk/fraud-proof";
import { buildCanonicalMidgardLedgerEntryOutputMaterial } from "@al-ft/midgard-validation/ledger-output-descriptor";
import { Effect } from "effect";

import { blockFault } from "../block-replay.faults.js";
import {
  authenticateFabricatedHistoryWitness,
  type FabricatedHistoryEnvironment,
} from "../fabricated-history-witness.js";
import { type LedgerMutation, LedgerValue } from "../ledger-store/ledger.js";
import type { BlockReplayMaterial } from "../replayed-ledger.js";
import type {
  readFreshTransitionTraceL1Events,
  TransitionTraceL1Event,
} from "../transition-trace/l1-events.js";
import { eventKeyFingerprint } from "../transition-trace/reconstruct.transition-trace-reconstruction.js";
import { projectTransitionDeposit } from "../transition-trace/replay.js";
import { withdrawalValidity } from "../withdrawal-mistag/prepare-withdrawal-mistag.js";
import { type ReplayInput, replayTransactions } from "./replay-transactions.js";

export type ReplayL1 = Pick<
  ReturnType<typeof readFreshTransitionTraceL1Events>,
  "network" | "depositPolicyId" | "hub"
>;

export type ReplayHistory = Readonly<{
  deposit: FabricatedHistoryEnvironment;
  withdrawal: FabricatedHistoryEnvironment;
  hubOraclePolicyId: string;
  network: ReplayL1["network"];
  minimumConfirmationDepth: number;
}>;

const withdrawalMutations = async (
  ledger: LedgerValue,
  info: WithdrawalInfo,
  infoCbor: string,
  payloadCbor: string,
): Promise<LedgerMutation[]> => {
  // The original body and signature must match, independent of the
  // validity tag supplied by the operator.
  if (
    withdrawalContentBytesCbor(plutusConstrFieldCbor(payloadCbor, [0, 1])) !==
    withdrawalContentBytesCbor(infoCbor)
  )
    throw blockFault("Withdrawal differs from its L1 history");
  const ref = info.body.l2_outref;
  const outRef = encodeMidgardSpendInputItem({
    txId: Buffer.from(ref.transactionId, "hex"),
    outputIndex: Number(ref.outputIndex),
  });
  const hex = outRef.toString("hex");
  const outputCbor = (await ledger.resolve([[hex, outRef]])).get(hex);
  const size =
    outputCbor === undefined
      ? 0
      : buildCanonicalMidgardLedgerEntryOutputMaterial({
          outRef,
          outputCbor,
        }).descriptor.cardanoValueSize;
  const { actualValid } = withdrawalValidity(
    info,
    plutusConstrFieldCbor(infoCbor, [0]),
    outputCbor,
    BigInt(size),
  );
  if (actualValid !== (info.validity === "WithdrawalIsValid"))
    throw blockFault("Withdrawal validity differs from the ledger predicate");
  return actualValid ? [{ type: "delete", outRef }] : [];
};

/** Structural admission fixed the event mapping, phase bands, fee increments,
 * adjacent roots and inclusion window. Check the independent history and
 * replay the effects in that order, using the same ledger for every phase. */
export const replayUserEvents = async ({
  input,
  l1,
  parent,
  material,
  referencesByEvent,
  history,
}: {
  input: ReplayInput;
  l1: ReplayL1;
  parent: LedgerValue;
  material: BlockReplayMaterial | undefined;
  referencesByEvent: ReadonlyMap<string, TransitionTraceL1Event>;
  history: ReplayHistory;
}): Promise<LedgerValue | undefined> => {
  const { evidence } = input;
  const { reconstruction: current, header } = evidence;
  if (current.withdrawals.length) await ledgerEd25519SignatureReady();

  let ledger = parent;
  let fees = 0n;
  let complete = false;
  try {
    for (let index = 0; index < current.transitionTrace.length; ) {
      const step = current.traceByStepIndex.get(BigInt(index))!.value;
      if (
        step.phase === "L2Transaction" ||
        step.phase === "ForcedTransaction"
      ) {
        const result = await replayTransactions(
          input,
          ledger,
          index,
          referencesByEvent,
          material,
        );
        if (!result) return undefined;
        ledger = result.ledger;
        fees = result.fees;
        index +=
          current.transactions.length + current.forcedTransactions.length;
        continue;
      }
      if (!material) return undefined;
      if (step.schema_version !== 1n)
        throw blockFault("L1 step schema differs from the deployed schema");
      const key = eventKeyFingerprint(step.event_key);
      const event = current.sourceEventsByFingerprint.get(key)!;
      const origin = referencesByEvent.get(key);
      const source: DaPayloadEntry = [
        event.entry.keyBytes.toString("hex"),
        event.entry.valueBytes.toString("hex"),
      ];
      let mutations: readonly LedgerMutation[];
      if (
        (event.phase !== "Deposit" && event.phase !== "Withdrawal") ||
        !origin ||
        origin.kind === "forcedTransaction"
      )
        return undefined;
      // The structural scan chose this exact order from the full L1 list.
      // Apply the fabricated-event family's deployment and payload bounds
      // to its admitted outputs without a new provider read per identity.
      const { captured } = await authenticateFabricatedHistoryWitness(
        {
          observation: evidence.observation,
          hubOraclePolicyId: history.hubOraclePolicyId,
          hubOracleUtxo: l1.hub,
          network: history.network,
          history: history[origin.kind],
          anchor: origin.utxo,
          ...(origin.retainedDataUtxo
            ? { retainedDataUtxo: origin.retainedDataUtxo }
            : {}),
        },
        event.phase,
        event.entry.key,
        history.minimumConfirmationDepth,
      );
      if (!captured)
        throw blockFault("Committed event is absent from L1 history");
      if (event.phase === "Deposit") {
        const { outRefCbor: outRef, outputCbor: output } =
          projectTransitionDeposit({
            history: origin.history,
            depositPolicyId: l1.depositPolicyId,
            network: l1.network,
            source: event,
            headerHash: evidence.headerHash,
          });
        mutations = [{ type: "insert", outRef, output }];
      } else {
        mutations = await withdrawalMutations(
          ledger,
          event.entry.value,
          source[1],
          captured.payloadCbor,
        );
      }
      const changes = await Effect.runPromise(
        material.replayUserEvent({ step, source, ledger }),
      );
      const expected = mutations[0];
      const change = changes[0];
      if (
        changes.length !== mutations.length ||
        (expected &&
          (!change ||
            change.key !== expected.outRef.toString("hex") ||
            (expected.type === "delete"
              ? change.output !== null
              : !change.output?.equals(expected.output))))
      )
        throw blockFault(
          "Projected L1 effect differs from authenticated replay",
        );
      // Strict application also excludes a second payable withdrawal and
      // insertion over an earlier event's output.
      const next = await ledger.apply(mutations);
      if (!(next instanceof LedgerValue)) return undefined;
      ledger = next;
      if (ledger.root !== step.post_utxos_root)
        throw blockFault("L1 transition root differs from replay");
      index++;
    }
    if (fees !== header.totalFees)
      throw blockFault("Header fees differ from replay");
    complete = true;
    return ledger;
  } finally {
    if (!complete && ledger !== parent) await ledger.beforeAccess();
  }
};
