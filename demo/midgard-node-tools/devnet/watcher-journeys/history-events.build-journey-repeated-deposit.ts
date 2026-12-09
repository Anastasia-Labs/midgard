import { wrapDaPayload } from "@al-ft/midgard-core/da-payload-envelope";
import { buildCanonicalBlockFixture } from "@al-ft/midgard-fault-proofs/test-support/canonical-block-evidence-fixture";
import { buildCountedRoot } from "@al-ft/midgard-fault-proofs/transition-trace/phas";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import { Data } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { type HistoryPredecessor } from "./history-cases.js";
import {
  type HistoryEventBlockInput,
  retainJourneyWithdrawals,
} from "./history-events.retain-journey-withdrawals.js";
import {
  checkedJourneyConstruction,
  journeyLedgerPairs,
} from "./journey-ledger.js";

/**
 * Repeat a deposit from an actual settled ancestor. The caller must stage and
 * retain the real settlement NFT separately; retained DA alone proves no
 * settlement. The honest control commits an empty continuation.
 */
export const buildJourneyRepeatedDeposit = async (
  input: HistoryEventBlockInput & {
    settled: HistoryPredecessor;
    honest?: boolean;
  },
) => {
  const entry = input.settled.payload.block_body.deposits[0];
  if (entry === undefined)
    throw new Error("Settled ancestor has no retained deposit event");
  if (input.settled.header.endTime > input.predecessor.header.endTime)
    throw new Error("Duplicate-event history is newer than the predecessor");
  const base = await buildCanonicalBlockFixture({
    transactions: [],
    utxos: journeyLedgerPairs(input.predecessor.ledgerEntries).map(
      ([key, value]) => ({
        key: Buffer.from(key, "hex"),
        value: Buffer.from(value, "hex"),
      }),
    ),
    startTime: input.predecessor.header.endTime,
    endTime: input.endTime,
    prevHeaderHash: input.predecessor.headerHash,
    prevUtxosRoot: input.predecessor.header.utxosRoot,
    minFeeA: input.predecessor.header.minFeeA,
    minFeeB: input.predecessor.header.minFeeB,
  });
  const eventKey: SDK.EventKey = {
    DepositEventKey: { deposit_id: Data.from(entry[0], SDK.OutputReference) },
  };
  const deposits: SDKDa.DaPayloadEntry[] = input.honest ? [] : [entry];
  const mappings: SDKDa.DaPayloadEntry[] = input.honest
    ? []
    : [
        [
          Data.to(eventKey, SDK.EventKey),
          Data.to({ step_index: 0n, phase: "Deposit" }, SDK.EventToStepValue),
        ],
      ];
  const transitions: SDKDa.DaPayloadEntry[] = input.honest
    ? []
    : [
        [
          Data.to(0n),
          Data.to(
            {
              schema_version: 1n,
              step_index: 0n,
              event_key: eventKey,
              phase: "Deposit",
              pre_utxos_root: base.header.prevUtxosRoot,
              post_utxos_root: base.header.utxosRoot,
              pre_fees_collected: 0n,
              post_fees_collected: 0n,
            },
            SDK.TransitionStep,
          ),
        ],
      ];
  const root = (domain: SDK.RootDomain, entries: SDKDa.DaPayloadEntry[]) =>
    buildCountedRoot(
      domain,
      entries.map(([key, value]) => ({
        key: Buffer.from(key, "hex"),
        value: Buffer.from(value, "hex"),
      })),
    );
  const [depositRoot, eventRoot, traceRoot] = await Promise.all([
    root(SDK.ROOT_DOMAINS.deposits, deposits),
    root(SDK.ROOT_DOMAINS.eventToStep, mappings),
    root(SDK.ROOT_DOMAINS.transitionTrace, transitions),
  ]);
  const eventCounts = {
    depositCount: BigInt(deposits.length),
    totalEventCount: BigInt(deposits.length),
    transitionStepCount: BigInt(deposits.length),
  };
  const counts = { ...base.payload.block_body.counts, ...eventCounts };
  // The header keeps the base header's pinned validation-trace pair; only the
  // body declares its validation-trace members.
  const header: SDK.Header = {
    ...base.header,
    ...eventCounts,
    operatorVkey: input.operatorVkey,
    blockSlot: input.blockSlot,
    expectedNetworkId: input.predecessor.header.expectedNetworkId,
    depositsRoot: depositRoot.root,
    eventToStepRoot: eventRoot.root,
    transitionTraceRoot: traceRoot.root,
  };
  const headerHash = await Effect.runPromise(SDK.hashBlockHeader(header));
  const payload: SDKDa.DaPayload = {
    ...base.payload,
    block_body: {
      ...base.payload.block_body,
      header,
      header_hash: headerHash,
      counts,
      deposits,
      event_to_step: mappings,
      transition_trace: transitions,
    },
  };
  return checkedJourneyConstruction(
    {
      header,
      headerHash,
      payload,
      payloadEnvelopeCbor: await wrapDaPayload(SDKDa.encodeDaPayload(payload), {
        mode: "identity",
      }),
    },
    input.predecessor.ledgerEntries,
  );
};

/** Deliberately repeat the unchanged withdrawal leaf from an earlier settled block. */
export const buildJourneyRepeatedWithdrawal = async (
  input: HistoryEventBlockInput & { settled: HistoryPredecessor },
) => {
  const entry = input.settled.payload.block_body.withdrawals[0];
  if (entry === undefined)
    throw new Error("Settled ancestor has no retained withdrawal event");
  if (input.settled.header.endTime > input.predecessor.header.endTime)
    throw new Error(
      "Repeated-withdrawal history is newer than the predecessor",
    );
  return retainJourneyWithdrawals({
    ...input,
    claims: [
      {
        id: Data.from(entry[0], SDK.OutputReference),
        infoCbor: entry[1],
      },
    ],
  });
};
