import * as CoreCodec from "@al-ft/midgard-core/codec";
import { computeHash28 } from "@al-ft/midgard-core/codec/hash";
import { buildCountedRoot } from "@al-ft/midgard-fault-proofs/transition-trace/phas";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import * as SDKFraudProof from "@al-ft/midgard-sdk/fraud-proof";
import {
  type DaBlock,
  type DaBlockEntry,
  daBlockEnvelope,
} from "@al-ft/midgard-sdk/test-support/da-block-bytes";
import type { createCanonicalMidgardLedgerDescriptorResolver } from "@al-ft/midgard-validation/ledger-output-descriptor";
import { Data } from "@lucid-evolution/lucid";

import type {
  AdversarialBuildContext,
  BuiltHeaderBlock,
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

export const byHex = (left: string, right: string): number =>
  left < right ? -1 : left > right ? 1 : 0;

export const sortEntries = (entries: readonly DaBlockEntry[]): DaBlockEntry[] =>
  [...entries].sort(([left], [right]) => byHex(left, right));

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
  computeHash28(Buffer.from(Data.to(header, SDK.Header), "hex")).toString(
    "hex",
  );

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

export const applyTxLedgerChanges = (
  ledger: Map<string, Buffer>,
  txId: Buffer,
  spendInputsPreimage: Buffer,
  outputsPreimage: Buffer,
  resolveDescriptor: ReturnType<
    typeof createCanonicalMidgardLedgerDescriptorResolver
  >,
): void => {
  try {
    for (const spendKey of CoreCodec.decodeMidgardFieldPreimage(
      spendInputsPreimage,
    )) {
      ledger.delete(Buffer.from(spendKey).toString("hex"));
    }
    const outputs = CoreCodec.decodeMidgardFieldPreimage(outputsPreimage);
    for (let index = 0; index < outputs.length; index += 1) {
      const outputCbor = Buffer.from(outputs[index]!);
      const outRef = CoreCodec.encodeMidgardSpendInputItem({
        txId,
        outputIndex: index,
      });
      try {
        resolveDescriptor({ outRef, outputCbor });
        ledger.set(outRef.toString("hex"), outputCbor);
      } catch {
        // Non-canonical outputs have no ledger descriptor.
      }
    }
  } catch {
    // Malformed field preimage; leave ledger unchanged.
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
  const withdrawals: DaBlockEntry[] = [
    [
      SDKFraudProof.committedWithdrawalKeyBytes(
        PLACEHOLDER_PREDECESSOR_WITHDRAWAL_ID,
      ),
      SDKFraudProof.committedWithdrawalValueBytes(
        PLACEHOLDER_PREDECESSOR_WITHDRAWAL_INFO,
      ),
    ],
  ];
  const eventToStep: DaBlockEntry[] = [
    [
      Data.to(eventKey, SDK.EventKey),
      Data.to({ step_index: 0n, phase: "Withdrawal" }, SDK.EventToStepValue),
    ],
  ];
  const transitionTrace: DaBlockEntry[] = [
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
  ];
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
  const payloadEnvelopeCbor = await daBlockEnvelope({
    header,
    withdrawals,
    eventToStep,
    transitionTrace,
  });
  return {
    header,
    headerHash: headerHashHex(header),
    payloadEnvelopeCbor,
    view: await SDKDa.decodeDaBlockView(payloadEnvelopeCbor),
  };
};
