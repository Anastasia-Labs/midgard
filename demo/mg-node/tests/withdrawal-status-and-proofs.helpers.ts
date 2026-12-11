import { ensureHash32 } from "@al-ft/midgard-core/codec/hash";
import { wrapDaPayload } from "@al-ft/midgard-core/da-payload-envelope";
import {
  buildMidgardMpfProofFoldTrace,
  type MidgardMpfProofStep,
} from "@al-ft/midgard-core/mpf-proof-fold";
import {
  encodeEventToStepValueCbor,
  encodeTransitionIntegerCbor,
  encodeTransitionStepCbor,
} from "@al-ft/midgard-fault-proofs/block-replay";
import { EMPTY_LEDGER_ROOT } from "@al-ft/midgard-fault-proofs/ledger-store";
import type { BlockReplayMaterial } from "@al-ft/midgard-fault-proofs/replayed-ledger";
import { buildCountedRoot } from "@al-ft/midgard-fault-proofs/transition-trace/phas";
import {
  ALICE_ADDR_BYTES,
  type BuiltTestBlock,
} from "@al-ft/midgard-replica/tests/test-block-builder";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import {
  FUNDED_OUTPUT_LOVELACE,
  makeOutput,
} from "@al-ft/midgard-validation/tests/validation-fixtures";
import { ledgerRootOver } from "@al-ft/midgard-validation/tests/validation-ledger-trie";
import { Data } from "@lucid-evolution/lucid";
import { Effect } from "effect";

export const OPERATOR_VKEY = "11".repeat(28);
export const ZERO_ROOT = "00".repeat(32);

const sdkProofToFoldSteps = (proof: SDK.Proof): MidgardMpfProofStep[] =>
  proof.map((step) => {
    if ("Branch" in step) {
      return {
        kind: "branch",
        skip: Number(step.Branch.skip),
        neighbors: Buffer.from(step.Branch.neighbors, "hex"),
      };
    }
    if ("Fork" in step) {
      return {
        kind: "fork",
        skip: Number(step.Fork.skip),
        neighbor: {
          nibble: Number(step.Fork.neighbor.nibble),
          prefix: Buffer.from(step.Fork.neighbor.prefix, "hex"),
          root: ensureHash32(
            Buffer.from(step.Fork.neighbor.root, "hex"),
            "test.fork.root",
          ),
        },
      };
    }
    return {
      kind: "leaf",
      skip: Number(step.Leaf.skip),
      key: ensureHash32(Buffer.from(step.Leaf.key, "hex"), "test.leaf.key"),
      value: ensureHash32(
        Buffer.from(step.Leaf.value, "hex"),
        "test.leaf.value",
      ),
    };
  });

export const verifyCountedMembershipProof = async (input: {
  readonly domain: SDK.RootDomain;
  readonly expectedRootHex: string;
  readonly eventIdHex: string;
  readonly infoCborHex: string;
  readonly phasRoot: string;
  readonly count: bigint;
  readonly proofCbor: string;
}): Promise<boolean> => {
  const proof = Data.from(input.proofCbor, SDK.Proof);
  const trace = buildMidgardMpfProofFoldTrace({
    key: Buffer.from(input.eventIdHex, "hex"),
    value: Buffer.from(input.infoCborHex, "hex"),
    steps: sdkProofToFoldSteps(proof),
  });
  const computedPhasRoot = Buffer.from(trace.terminal.includingRoot).toString(
    "hex",
  );
  if (computedPhasRoot !== input.phasRoot) return false;
  const computedCountedRoot = await Effect.runPromise(
    SDK.commitCountedRootProgram({
      domain: input.domain,
      phasRoot: computedPhasRoot,
      count: input.count,
    }),
  );
  return computedCountedRoot === input.expectedRootHex;
};

export const sampleWithdrawalInfoCbor = (
  l2OutRefTxHex: string,
  validity: SDK.WithdrawalValidity,
): string =>
  Data.to(
    {
      body: {
        l2_outref: { transactionId: l2OutRefTxHex, outputIndex: 0n },
        l2_owner: "aa".repeat(28),
        l2_value: new Map([["", new Map([["", 2_000_000n]])]]),
        l1_address: {
          paymentCredential: { PublicKeyCredential: ["aa".repeat(28)] },
          stakeCredential: null,
        },
        l1_datum: "NoDatum",
      },
      signature: ["bb".repeat(32), "cc".repeat(64)],
      validity,
    } as unknown as SDK.WithdrawalInfo,
    SDK.WithdrawalInfo,
  );

export const sampleDepositInfoCbor = (tagByte: number): string =>
  Data.to(
    {
      l2_address: {
        paymentCredential: {
          PublicKeyCredential: [
            tagByte.toString(16).padStart(2, "0").repeat(28),
          ],
        },
        stakeCredential: null,
      },
      l2_network_id: 0n,
      l2_datum: null,
    } as unknown as SDK.DepositInfo,
    SDK.DepositInfo,
  );

type EventBlockAction =
  | Readonly<{
      kind: "deposit";
      txHashHex: string;
      outputIndex: number;
      outRef: Buffer;
      infoCbor: string;
      addressBytes?: Buffer;
    }>
  | Readonly<{
      kind: "withdrawal";
      txHashHex: string;
      outputIndex: number;
      infoCbor: string;
      spendOutRef?: Buffer;
    }>;

export const buildEventBlock = async (input: {
  readonly prevHeaderHash: string;
  readonly preLedger: ReadonlyMap<string, Buffer>;
  readonly endTime: bigint;
  readonly actions: readonly EventBlockAction[];
}): Promise<
  BuiltTestBlock & { readonly withdrawalEventIds: readonly string[] }
> => {
  const ledger = new Map<string, Buffer>(input.preLedger);
  const rootOf = async (entries: ReadonlyMap<string, Buffer>) =>
    entries.size === 0
      ? EMPTY_LEDGER_ROOT
      : (
          await ledgerRootOver(
            [...entries].map(([key, output]) => ({
              outRef: Buffer.from(key, "hex"),
              output,
            })),
          )
        ).toString("hex");
  const preRoot = await rootOf(ledger);
  let currentRoot = preRoot;
  const userEvents = new Map<
    string,
    { readonly key: string; readonly output: Buffer | null }[]
  >();
  const body = {
    withdrawals: [] as SDKDa.DaPayloadEntry[],
    forced_transactions: [] as SDKDa.DaPayloadEntry[],
    transactions: [] as SDKDa.DaPayloadEntry[],
    deposits: [] as SDKDa.DaPayloadEntry[],
    transition_trace: [] as SDKDa.DaPayloadEntry[],
    event_to_step: [] as SDKDa.DaPayloadEntry[],
    validation_traces: [] as SDKDa.DaPayloadEntry[],
    transaction_preimages: [] as SDKDa.DaPayloadEntry[],
    forced_transaction_preimages: [] as SDKDa.DaPayloadEntry[],
  };
  const depositEventIds: string[] = [];
  const withdrawalEventIds: string[] = [];

  for (const [index, action] of input.actions.entries()) {
    const id = {
      transactionId: action.txHashHex,
      outputIndex: BigInt(action.outputIndex),
    };
    const idCbor = Data.to(id, SDK.OutputReference);
    let eventKey: SDK.EventKey;
    let phase: SDK.TransitionPhase;
    if (action.kind === "deposit") {
      phase = "Deposit";
      depositEventIds.push(idCbor);
      eventKey = { DepositEventKey: { deposit_id: id } };
      body.deposits.push([idCbor, action.infoCbor]);
      const output = makeOutput(
        FUNDED_OUTPUT_LOVELACE,
        action.addressBytes ?? ALICE_ADDR_BYTES,
      );
      const keyHex = action.outRef.toString("hex");
      userEvents.set(idCbor, [{ key: keyHex, output }]);
      ledger.set(keyHex, output);
    } else {
      phase = "Withdrawal";
      withdrawalEventIds.push(idCbor);
      eventKey = { WithdrawalEventKey: { withdrawal_id: id } };
      body.withdrawals.push([idCbor, action.infoCbor]);
      if (action.spendOutRef !== undefined) {
        const keyHex = action.spendOutRef.toString("hex");
        userEvents.set(idCbor, [{ key: keyHex, output: null }]);
        ledger.delete(keyHex);
      } else {
        userEvents.set(idCbor, []);
      }
    }
    const postRoot = await rootOf(ledger);
    body.transition_trace.push([
      encodeTransitionIntegerCbor(BigInt(index)).toString("hex"),
      encodeTransitionStepCbor({
        schema_version: 1n,
        step_index: BigInt(index),
        event_key: eventKey,
        phase,
        pre_utxos_root: currentRoot,
        post_utxos_root: postRoot,
        pre_fees_collected: 0n,
        post_fees_collected: 0n,
      }).toString("hex"),
    ]);
    body.event_to_step.push([
      Data.to(eventKey, SDK.EventKey),
      encodeEventToStepValueCbor({
        step_index: BigInt(index),
        phase,
      }).toString("hex"),
    ]);
    currentRoot = postRoot;
  }

  const depositsRoot =
    body.deposits.length === 0
      ? SDK.EMPTY_MERKLE_TREE_ROOT
      : (
          await buildCountedRoot(
            "DepositsRootDomain",
            body.deposits.map(([k, v]) => ({
              key: Buffer.from(k, "hex"),
              value: Buffer.from(v, "hex"),
            })),
          )
        ).root;
  const withdrawalsRoot =
    body.withdrawals.length === 0
      ? SDK.EMPTY_MERKLE_TREE_ROOT
      : (
          await buildCountedRoot(
            "WithdrawalsRootDomain",
            body.withdrawals.map(([k, v]) => ({
              key: Buffer.from(k, "hex"),
              value: Buffer.from(v, "hex"),
            })),
          )
        ).root;

  const header: SDK.Header = {
    prevUtxosRoot: preRoot,
    utxosRoot: currentRoot,
    withdrawalsRoot,
    forcedTransactionsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
    transactionsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
    depositsRoot,
    transitionTraceRoot: ZERO_ROOT,
    eventToStepRoot: ZERO_ROOT,
    validationTracesRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
    withdrawalCount: BigInt(body.withdrawals.length),
    forcedTransactionCount: 0n,
    l2TransactionCount: 0n,
    depositCount: BigInt(body.deposits.length),
    totalEventCount: BigInt(input.actions.length),
    transitionStepCount: BigInt(body.transition_trace.length),
    validationTraceCount: 0n,
    startTime: input.endTime - 1_000n,
    endTime: input.endTime,
    blockSlot: 0n,
    expectedNetworkId: 0n,
    minFeeA: 0n,
    minFeeB: 0n,
    totalFees: 0n,
    prevHeaderHash: input.prevHeaderHash,
    operatorVkey: OPERATOR_VKEY,
    protocolVersion: 1n,
  };
  const headerHash = await Effect.runPromise(SDK.hashBlockHeader(header));
  const payload = {
    version: 1n,
    block_body: {
      header,
      header_hash: headerHash,
      ...body,
      validation_trace_witnesses: [],
      counts: {
        withdrawalCount: header.withdrawalCount,
        forcedTransactionCount: 0n,
        l2TransactionCount: 0n,
        depositCount: header.depositCount,
        totalEventCount: header.totalEventCount,
        transitionStepCount: header.transitionStepCount,
        validationTraceCount: 0n,
      },
    },
  } as unknown as SDKDa.DaPayload;
  const material: BlockReplayMaterial = {
    blockTimeMs: Number(input.endTime),
    replayUserEvent: ({ source }) => {
      const edits = userEvents.get(source[0]);
      return edits === undefined
        ? Effect.fail(new Error(`missing event ${source[0]}`))
        : Effect.succeed(edits);
    },
    verifyForcedSource: () => Effect.void,
  };
  return {
    headerHash,
    prevHeaderHash: input.prevHeaderHash,
    header,
    payloadEnvelopeCbor: await wrapDaPayload(SDKDa.encodeDaPayload(payload), {
      mode: "identity",
    }),
    material,
    postLedger: ledger,
    txIds: [],
    depositEventIds,
    withdrawalEventIds,
  };
};
