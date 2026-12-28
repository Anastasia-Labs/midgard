import {
  computeHash28,
  encodeMidgardSpendInputItem,
} from "@al-ft/midgard-core";
import { type L1SlotConfig } from "@al-ft/midgard-core/l1-slot-config";
import {
  aikenSerialisedPlutusDataCborPreservingMapOrder,
  plutusConstrFieldCbor,
} from "@al-ft/midgard-core/plutus-data-cbor";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import * as SDKFraudProof from "@al-ft/midgard-sdk/fraud-proof";
import {
  type DaBlock,
  type DaBlockEntry,
  daBlockEnvelope,
} from "@al-ft/midgard-sdk/test-support/da-block-bytes";
import { createCanonicalMidgardLedgerDescriptorResolver } from "@al-ft/midgard-validation/ledger-output-descriptor";
import { deriveCanonicalOriginalDepositTransitionEffect } from "@al-ft/midgard-validation/transition-effect";
import { type Assets, Data } from "@lucid-evolution/lucid";

import {
  buildCanonicalBlockFixture,
  countedEntriesRoot,
} from "../helpers/canonical-block-evidence-fixture.js";
import { withPlaceholderWithdrawalBlock } from "../helpers/canonical-block-evidence-fixture.with-placeholder-withdrawal.js";
import {
  EMULATOR_DEPLOYMENT_L1_SLOT_CONFIG,
  fixtureBlockSlotUnder,
} from "./emulator/header-fixtures.js";
import { fixtureLedgerAfter, fixtureLedgerEntries } from "./fixture-ledger.js";

/** The block's bytes, its header hash and its view. */
export const sealDepositBlock = async (block: DaBlock) => {
  const payloadEnvelopeCbor = await daBlockEnvelope(block);
  return {
    block,
    header: block.header,
    headerHash: computeHash28(SDK.encodeHeaderCbor(block.header)).toString(
      "hex",
    ),
    payloadEnvelopeCbor,
    view: await SDKDa.decodeDaBlockView(payloadEnvelopeCbor),
  };
};

type DepositEventInput =
  | { event: SDK.DepositEvent; eventCbor?: never }
  | { eventCbor: string; event?: never };

export type RetainedDepositEvent = DepositEventInput & {
  originalAssets: Assets;
  honest: boolean;
};

const retainedDepositEvent = (input: DepositEventInput) => {
  if (input.event !== undefined && input.eventCbor !== undefined)
    throw new Error(
      "Retained deposit fixture received competing event encodings",
    );
  const eventCbor = aikenSerialisedPlutusDataCborPreservingMapOrder(
    input.eventCbor ?? Data.to(input.event!, SDK.DepositEvent),
  );
  const event = Data.from(eventCbor, SDK.DepositEvent);
  return { event, infoCbor: plutusConstrFieldCbor(eventCbor, [1]) };
};

/** Build deposit transitions from actual event outputs and the retained prior ledger. */
export const depositEventsRetainedBlock = async (input: {
  /** The slot mapping of the chain the block commits on. */
  l1SlotConfig: L1SlotConfig;
  operatorVkey: string;
  startTime: bigint;
  endTime: bigint;
  blockSlot: bigint;
  prevHeaderHash: string;
  prevUtxosRoot: string;
  /** Defaults to the fixture ledger recorded for `prevUtxosRoot`. */
  priorLedger?: readonly SDKDa.DaPayloadEntry[];
  events: readonly RetainedDepositEvent[];
  /** The L2 fee schedule the header commits; zero unless given. */
  minFeeA?: bigint;
  minFeeB?: bigint;
}) => {
  const ledger = new Map(
    input.priorLedger ?? fixtureLedgerEntries(input.prevUtxosRoot),
  );
  // The ledger is rebuilt after every insertion; each entry's descriptor is
  // derived once across the rebuilds.
  const ledgerDescriptor = createCanonicalMidgardLedgerDescriptorResolver();
  const buildLedger = () =>
    buildCanonicalBlockFixture({
      transactions: [],
      utxos: [...ledger].map(([key, value]) => ({
        key: Buffer.from(key, "hex"),
        value: Buffer.from(value, "hex"),
      })),
      startTime: input.startTime,
      endTime: input.endTime,
      prevHeaderHash: input.prevHeaderHash,
      prevUtxosRoot: input.prevUtxosRoot,
      minFeeA: input.minFeeA,
      minFeeB: input.minFeeB,
      ledgerDescriptor,
    });
  let base = await buildLedger();
  if (base.header.utxosRoot !== input.prevUtxosRoot)
    throw new Error("Retained prior ledger differs from the predecessor root");
  const entries: Record<
    "deposits" | "eventToStep" | "transitionTrace",
    DaBlockEntry[]
  > = { deposits: [], eventToStep: [], transitionTrace: [] };
  const events = input.events
    .map((item) => ({ ...item, ...retainedDepositEvent(item) }))
    .sort((a, b) =>
      Data.to(a.event.id, SDK.OutputReference).localeCompare(
        Data.to(b.event.id, SDK.OutputReference),
      ),
    );
  for (const [index, item] of events.entries()) {
    const { id, info } = item.event;
    const effect = deriveCanonicalOriginalDepositTransitionEffect({
      configuredNetwork: "Custom",
      eventId: id,
      l2Address: info.l2_address,
      l2NetworkId: info.l2_network_id,
      l2DatumCbor:
        info.l2_datum === null
          ? null
          : Buffer.from(plutusConstrFieldCbor(item.infoCbor, [2, 0]), "hex"),
      originalAssets: {
        ...item.originalAssets,
        lovelace: item.originalAssets.lovelace! + (item.honest ? 0n : 1n),
      },
    });
    const operation = effect.operations[0];
    if (operation?.type !== "insert")
      throw new Error("Deposit fixture has no insertion");
    const key = encodeMidgardSpendInputItem({
      txId: Buffer.from(id.transactionId, "hex"),
      outputIndex: Number(id.outputIndex),
    }).toString("hex");
    if (ledger.has(key))
      throw new Error("Deposit fixture repeats an existing ledger output");
    const preRoot = base.header.utxosRoot;
    ledger.set(key, operation.outputCbor.toString("hex"));
    base = await buildLedger();
    const eventKey: SDK.EventKey = { DepositEventKey: { deposit_id: id } };
    const stepIndex = BigInt(index);
    entries.deposits.push([
      SDKFraudProof.committedDepositKeyBytes(id),
      item.infoCbor,
    ]);
    entries.eventToStep.push([
      Data.to(eventKey, SDK.EventKey),
      Data.to(
        { step_index: stepIndex, phase: "Deposit" },
        SDK.EventToStepValue,
      ),
    ]);
    entries.transitionTrace.push([
      Data.to(stepIndex),
      Data.to(
        {
          schema_version: 1n,
          step_index: stepIndex,
          event_key: eventKey,
          phase: "Deposit",
          pre_utxos_root: preRoot,
          post_utxos_root: base.header.utxosRoot,
          pre_fees_collected: 0n,
          post_fees_collected: 0n,
        },
        SDK.TransitionStep,
      ),
    ]);
  }
  for (const values of Object.values(entries))
    values.sort(([a], [b]) => a.localeCompare(b));
  const header = {
    ...base.header,
    depositCount: BigInt(events.length),
    totalEventCount: BigInt(events.length),
    transitionStepCount: BigInt(events.length),
    operatorVkey: input.operatorVkey,
    blockSlot: fixtureBlockSlotUnder(
      input.l1SlotConfig,
      input.endTime,
      input.blockSlot,
    ),
    depositsRoot: await countedEntriesRoot(
      SDK.ROOT_DOMAINS.deposits,
      entries.deposits,
    ),
    eventToStepRoot: await countedEntriesRoot(
      SDK.ROOT_DOMAINS.eventToStep,
      entries.eventToStep,
    ),
    transitionTraceRoot: await countedEntriesRoot(
      SDK.ROOT_DOMAINS.transitionTrace,
      entries.transitionTrace,
    ),
  };
  const sealed = await sealDepositBlock({ ...base.block, ...entries, header });
  return {
    ...sealed,
    protocolFees: base.protocolFees,
    postLedgerEntries: [...ledger].map(([outRef, output]) => ({
      outRef: Buffer.from(outRef, "hex"),
      output: Buffer.from(output, "hex"),
    })),
  };
};

export const transitionTraceDepositRetainedFixture = async (
  input: DepositEventInput & {
    operatorVkey: string;
    now: number;
    originalAssets: Assets;
    honest?: boolean;
  },
) => {
  const { operatorVkey, now, originalAssets, honest = false } = input;
  const predecessor = await withPlaceholderWithdrawalBlock(
    await depositEventsRetainedBlock({
      l1SlotConfig: EMULATOR_DEPLOYMENT_L1_SLOT_CONFIG,
      operatorVkey,
      startTime: BigInt(now),
      endTime: BigInt(now + 60_000),
      blockSlot: 9n,
      prevHeaderHash: SDK.GENESIS_HEADER_HASH,
      prevUtxosRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
      priorLedger: [],
      events: [],
    }),
  );
  const current = await depositEventsRetainedBlock({
    l1SlotConfig: EMULATOR_DEPLOYMENT_L1_SLOT_CONFIG,
    operatorVkey,
    startTime: predecessor.header.endTime,
    endTime: BigInt(now + 120_000),
    blockSlot: 10n,
    prevHeaderHash: predecessor.headerHash,
    prevUtxosRoot: predecessor.header.utxosRoot,
    priorLedger: fixtureLedgerAfter(predecessor.header),
    events: [{ ...input, originalAssets, honest }],
  });
  return { predecessor, current };
};
