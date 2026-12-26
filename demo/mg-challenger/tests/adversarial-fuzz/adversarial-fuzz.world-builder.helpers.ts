import { Trie } from "@aiken-lang/merkle-patricia-forestry";
import * as CoreCodec from "@al-ft/midgard-core/codec";
import { ledgerEntryLeaf } from "@al-ft/midgard-fault-proofs/ledger-at";
import { buildCountedRoot } from "@al-ft/midgard-fault-proofs/transition-trace/phas";
import * as SDK from "@al-ft/midgard-sdk/core";
import type * as SDKDa from "@al-ft/midgard-sdk/da";
import * as SDKFraudProof from "@al-ft/midgard-sdk/fraud-proof";
import {
  type DaBlock,
  type DaBlockEntry,
  daBlockEnvelope,
} from "@al-ft/midgard-sdk/test-support/da-block-bytes";
import type { createCanonicalMidgardLedgerDescriptorResolver } from "@al-ft/midgard-validation/ledger-output-descriptor";
import { Data } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import type {
  AdversarialBuildContext,
  BuiltHeaderBlock,
  CanonicalLedgerEntry,
} from "./adversarial-fuzz.types.js";

const PLACEHOLDER_PREDECESSOR_WITHDRAWAL_ID: SDK.OutputReference = {
  transactionId: "d5".repeat(32),
  outputIndex: 0n,
};

const PLACEHOLDER_PREDECESSOR_WITHDRAWAL_INFO: SDK.WithdrawalInfo = {
  body: {
    l2_outref: PLACEHOLDER_PREDECESSOR_WITHDRAWAL_ID,
    l2_owner: "d6".repeat(28),
    l2_value: new Map([["", new Map([["", 2_000_000n]])]]),
    l1_address: {
      paymentCredential: { PublicKeyCredential: ["d7".repeat(28)] },
      stakeCredential: null,
    },
    l1_datum: "NoDatum",
  },
  signature: ["d8".repeat(32), "d9".repeat(64)],
  validity: "IncorrectWithdrawalSignature",
};

const EMPTY_DA_ENTRIES: readonly SDKDa.DaPayloadEntry[] = Object.freeze([]);

const normalizeMpfRoot = (hash: Uint8Array | null | undefined): string => {
  if (hash === null || hash === undefined) return SDK.EMPTY_MERKLE_TREE_ROOT;
  const hex = Buffer.from(hash).toString("hex");
  return hex === "00".repeat(32) ? SDK.EMPTY_MERKLE_TREE_ROOT : hex;
};

export type DescriptorResolver = ReturnType<
  typeof createCanonicalMidgardLedgerDescriptorResolver
>;

export type IncrementalLedger = Readonly<{
  readonly root: () => string;
  readonly deleteKey: (outRefHex: string) => Promise<void>;
  readonly setEntry: (
    outRef: Buffer,
    output: Buffer,
    leaf: Buffer,
  ) => Promise<void>;
  readonly entries: () => readonly CanonicalLedgerEntry[];
}>;

export const createIncrementalLedger = async (
  predecessorLedger: readonly CanonicalLedgerEntry[],
  resolveDescriptor: DescriptorResolver,
): Promise<IncrementalLedger> => {
  const outputs = new Map<string, Buffer>();
  const trieEntries: { key: Buffer; value: Buffer }[] = [];
  for (const entry of predecessorLedger) {
    const outRef = Buffer.from(entry.outRef);
    const output = Buffer.from(entry.output);
    const keyHex = outRef.toString("hex");
    if (outputs.has(keyHex)) continue;
    const leaf = ledgerEntryLeaf(
      { outRef, output },
      "adversarial-fuzz",
      resolveDescriptor,
    ).leaf;
    outputs.set(keyHex, output);
    trieEntries.push({ key: outRef, value: leaf });
  }
  let trie =
    trieEntries.length === 0 ? new Trie() : await Trie.fromList(trieEntries);

  return {
    root: () =>
      outputs.size === 0
        ? SDK.EMPTY_MERKLE_TREE_ROOT
        : normalizeMpfRoot(trie.hash),
    deleteKey: async (outRefHex) => {
      const keyHex = outRefHex.toLowerCase();
      if (!outputs.has(keyHex)) return;
      outputs.delete(keyHex);
      trie = await trie.delete(Buffer.from(keyHex, "hex"));
    },
    setEntry: async (outRef, output, leaf) => {
      const keyBuf = Buffer.from(outRef);
      const keyHex = keyBuf.toString("hex");
      if (outputs.has(keyHex)) {
        trie = await trie.delete(keyBuf);
      }
      outputs.set(keyHex, Buffer.from(output));
      trie = await trie.insert(keyBuf, Buffer.from(leaf));
    },
    entries: () =>
      Object.freeze(
        [...outputs.entries()]
          .map(([keyHex, output]) => ({
            outRef: Buffer.from(keyHex, "hex"),
            output,
          }))
          .sort((a, b) => Buffer.compare(a.outRef, b.outRef)),
      ),
  };
};

const byHex = (left: string, right: string): number =>
  left < right ? -1 : left > right ? 1 : 0;

export const freezeDaEntries = (
  entries: readonly DaBlockEntry[],
): readonly SDKDa.DaPayloadEntry[] => {
  const sorted: SDKDa.DaPayloadEntry[] = entries
    .map(
      ([key, value]): SDKDa.DaPayloadEntry => [
        key.toLowerCase(),
        value.toLowerCase(),
      ],
    )
    .sort(([left], [right]) => byHex(left, right));
  for (const entry of sorted) Object.freeze(entry);
  return Object.freeze(sorted);
};

export const countedHexRoot = async (
  domain: SDK.RootDomain,
  entries: readonly DaBlockEntry[],
): Promise<string> =>
  (
    await buildCountedRoot(
      domain,
      entries.map(([key, value]) => ({
        key: Buffer.from(key, "hex"),
        value: Buffer.from(value, "hex"),
      })),
    )
  ).root;

export const headerHashHex = (header: SDK.Header): string =>
  Effect.runSync(SDK.hashBlockHeader(header));

export const daBlockFromView = (
  view: SDKDa.DaBlockView,
  header: SDK.Header,
): DaBlock => {
  const forcedTxByKey = new Map(view.forced_transaction_preimages);
  return {
    header,
    transactions: view.transaction_preimages.map(([id, tx]) => ({ id, tx })),
    withdrawals: view.withdrawals,
    deposits: view.deposits,
    forcedTransactions: view.forced_transactions.map(([key, value]) => ({
      key,
      value,
      tx: forcedTxByKey.get(key) ?? "",
    })),
    transitionTrace: view.transition_trace,
    eventToStep: view.event_to_step,
  };
};

export const applyTxLedgerChanges = async (
  ledger: IncrementalLedger,
  txId: Buffer,
  spendInputsPreimage: Buffer,
  outputsPreimage: Buffer,
  resolveDescriptor: DescriptorResolver,
): Promise<void> => {
  let spendKeys: readonly Uint8Array[];
  let outputs: readonly Uint8Array[];
  try {
    spendKeys = CoreCodec.decodeMidgardFieldPreimage(spendInputsPreimage);
    outputs = CoreCodec.decodeMidgardFieldPreimage(outputsPreimage);
  } catch {
    // Malformed field preimage; leave ledger unchanged.
    return;
  }
  for (const spendKey of spendKeys) {
    await ledger.deleteKey(Buffer.from(spendKey).toString("hex"));
  }
  for (let index = 0; index < outputs.length; index += 1) {
    const outputCbor = Buffer.from(outputs[index]!);
    const outRef = CoreCodec.encodeMidgardSpendInputItem({
      txId,
      outputIndex: index,
    });
    let descriptor: Buffer;
    try {
      descriptor = resolveDescriptor({ outRef, outputCbor });
    } catch {
      // Non-canonical outputs have no ledger descriptor.
      continue;
    }
    await ledger.setEntry(outRef, outputCbor, descriptor);
  }
};

export const buildPredecessorBlock = async (input: {
  readonly ctx: AdversarialBuildContext;
  readonly expectedNetworkId: bigint;
  readonly predecessorRoot: string;
  readonly endTime: bigint;
}): Promise<BuiltHeaderBlock> => {
  const eventKey: SDK.EventKey = {
    WithdrawalEventKey: {
      withdrawal_id: PLACEHOLDER_PREDECESSOR_WITHDRAWAL_ID,
    },
  };
  const withdrawals = freezeDaEntries([
    [
      SDKFraudProof.committedWithdrawalKeyBytes(
        PLACEHOLDER_PREDECESSOR_WITHDRAWAL_ID,
      ),
      SDKFraudProof.committedWithdrawalValueBytes(
        PLACEHOLDER_PREDECESSOR_WITHDRAWAL_INFO,
      ),
    ],
  ]);
  const eventToStep = freezeDaEntries([
    [
      Data.to(eventKey, SDK.EventKey),
      Data.to({ step_index: 0n, phase: "Withdrawal" }, SDK.EventToStepValue),
    ],
  ]);
  const transitionTrace = freezeDaEntries([
    [
      Data.to(0n),
      Data.to(
        {
          schema_version: 1n,
          step_index: 0n,
          event_key: eventKey,
          phase: "Withdrawal",
          pre_utxos_root: input.ctx.genesisUtxosRoot,
          post_utxos_root: input.predecessorRoot,
          pre_fees_collected: 0n,
          post_fees_collected: 0n,
        },
        SDK.TransitionStep,
      ),
    ],
  ]);
  const header: SDK.Header = {
    prevUtxosRoot: input.ctx.genesisUtxosRoot,
    utxosRoot: input.predecessorRoot,
    withdrawalsRoot: await countedHexRoot(
      SDK.ROOT_DOMAINS.withdrawals,
      withdrawals,
    ),
    forcedTransactionsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
    transactionsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
    depositsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
    transitionTraceRoot: await countedHexRoot(
      SDK.ROOT_DOMAINS.transitionTrace,
      transitionTrace,
    ),
    eventToStepRoot: await countedHexRoot(
      SDK.ROOT_DOMAINS.eventToStep,
      eventToStep,
    ),
    validationTracesRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
    withdrawalCount: 1n,
    forcedTransactionCount: 0n,
    l2TransactionCount: 0n,
    depositCount: 0n,
    totalEventCount: 1n,
    transitionStepCount: 1n,
    validationTraceCount: 0n,
    startTime: input.ctx.genesisEndTime,
    endTime: input.endTime,
    blockSlot: input.ctx.blockSlotFor(input.endTime),
    expectedNetworkId: input.expectedNetworkId,
    minFeeA: 0n,
    minFeeB: 0n,
    totalFees: 0n,
    prevHeaderHash: input.ctx.genesisHeaderHash,
    operatorVkey: input.ctx.operatorVkey,
    protocolVersion: 1n,
  };
  const view: SDKDa.DaBlockView = Object.freeze({
    withdrawals,
    forced_transactions: EMPTY_DA_ENTRIES,
    transactions: EMPTY_DA_ENTRIES,
    transaction_preimages: EMPTY_DA_ENTRIES,
    forced_transaction_preimages: EMPTY_DA_ENTRIES,
    deposits: EMPTY_DA_ENTRIES,
    transition_trace: transitionTrace,
    event_to_step: eventToStep,
  });
  const payloadEnvelopeCbor = await daBlockEnvelope(
    daBlockFromView(view, header),
  );
  return {
    header,
    headerHash: headerHashHex(header),
    payloadEnvelopeCbor,
    view,
  };
};
