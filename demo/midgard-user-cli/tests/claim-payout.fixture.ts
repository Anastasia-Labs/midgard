import { writeFileSync } from "node:fs";
import { join } from "node:path";

import {
  aikenSerialisedPlutusDataCborPreservingMapOrder,
  plutusConstrFieldCbor,
  replacePlutusConstrFieldCbor,
} from "@al-ft/midgard-core/plutus-data-cbor";
import {
  addressDataFromBech32,
  castConfirmedStateToData,
  commitCountedRootProgram,
  type ConfirmedState,
  EMPTY_MERKLE_TREE_ROOT,
  encodeLinkedListNodeView,
  hashBlockHeader,
  type Header,
  type LinkedListNodeView,
  WithdrawalValidity,
} from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import {
  buildUnsignedDepositTxWithMetadataProgram,
  buildUnsignedWithdrawalTxWithMetadataProgram,
  orderToDepositUTxO,
  orderToWithdrawalUTxO,
} from "@al-ft/midgard-sdk/users";
import { buildPhasMembershipProof } from "@al-ft/midgard-validation/phas-proof";
import {
  Data,
  getAddressDetails,
  Lucid,
  type LucidEvolution,
  toUnit,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { type UserCliDeps } from "../src/deps.js";
import { type UserNode } from "../src/node.js";
import { runUserCli } from "../src/run.js";
import {
  bootstrapClaimEmulator,
  dummySignature,
} from "./claim-payout.emulator.js";
import { writeClaimManifest } from "./claim-payout.manifest.js";

const { STATE_QUEUE_ROOT_ASSET_NAME } = SDKStateQueue;

export const setupClaimScene = async (options?: {
  readonly reserveCoins?: readonly bigint[];
}) => {
  const ctx = await bootstrapClaimEmulator(options);
  const {
    emulator,
    slotConfig,
    operator,
    userLucid,
    user,
    recipient,
    refundTarget,
    submit,
    funding,
    hubPolicy,
    stateQueueScript,
    stateQueuePolicy,
    stateQueueAddress,
    settlementScript,
    settlementPolicy,
    settlementAddress,
    pair,
    reserve,
    depListRef,
    wdListRef,
    userContracts,
  } = ctx;
  const { dir, manifestPath, seedFile } = writeClaimManifest(ctx);
  const admitDeposit = async (lovelace: bigint) => {
    const now = emulator.now();
    const built = await Effect.runPromise(
      buildUnsignedDepositTxWithMetadataProgram(userLucid, userContracts, {
        l2Address: user.address,
        l2Datum: null,
        lovelace,
        additionalAssets: {},
        validity: { validFrom: now, validTo: now + 30_000 },
        referenceScripts: { depositMinting: depListRef },
      }),
    );
    await submit(built.tx);
    emulator.awaitSlot(50);
    const listUtxos = await userLucid.utxosAt(
      pair.deposit.list.spendingScriptAddress,
    );
    const orderUtxo = listUtxos.find(
      (u) => (u.assets[built.metadata.depositAuthUnit] ?? 0n) === 1n,
    )!;
    const depositOrder = await Effect.runPromise(
      orderToDepositUTxO(orderUtxo, [], {
        policyId: pair.deposit.list.policyId,
        address: pair.deposit.list.spendingScriptAddress,
        retentionAddress: pair.deposit.retention.spendingScriptAddress,
        inlineLimitBytes: pair.deposit.recipe.inlineLimitBytes,
      }),
    );
    const infoCbor = aikenSerialisedPlutusDataCborPreservingMapOrder(
      plutusConstrFieldCbor(depositOrder.history.payloadCbor, [0, 1]),
    );
    return {
      eventIdHex: built.metadata.depositEventId,
      inclusionTime: built.metadata.inclusionTime,
      infoCbor,
    };
  };

  const admitWithdrawal = async (
    l2Lovelace: bigint,
    orderLovelace?: bigint,
  ) => {
    const now = emulator.now();
    const l2Owner = getAddressDetails(user.address).paymentCredential!.hash;
    const built = await Effect.runPromise(
      buildUnsignedWithdrawalTxWithMetadataProgram(userLucid, userContracts, {
        body: {
          l2_outref: { transactionId: "12".repeat(32), outputIndex: 0n },
          l2_owner: l2Owner,
          l2_value: new Map([["", new Map([["", l2Lovelace]])]]),
          l1_address: Effect.runSync(addressDataFromBech32(recipient.address)),
          l1_datum: "NoDatum",
        },
        refundAddress: Effect.runSync(
          addressDataFromBech32(refundTarget.address),
        ),
        refundDatum: "NoDatum",
        signature: dummySignature(),
        validity: { validFrom: now, validTo: now + 30_000 },
        ...(orderLovelace === undefined ? {} : { lovelace: orderLovelace }),
        referenceScripts: { withdrawalMinting: wdListRef },
      }),
    );
    await submit(built.tx);
    emulator.awaitSlot(50);
    const listUtxos = await userLucid.utxosAt(
      pair.withdrawal.list.spendingScriptAddress,
    );
    const orderUtxo = listUtxos.find(
      (u) => (u.assets[built.metadata.withdrawalAuthUnit] ?? 0n) === 1n,
    )!;
    const withdrawalOrder = await Effect.runPromise(
      orderToWithdrawalUTxO(orderUtxo, [], {
        policyId: pair.withdrawal.list.policyId,
        address: pair.withdrawal.list.spendingScriptAddress,
        retentionAddress: pair.withdrawal.retention.spendingScriptAddress,
        inlineLimitBytes: pair.withdrawal.recipe.inlineLimitBytes,
      }),
    );
    const infoCbor = aikenSerialisedPlutusDataCborPreservingMapOrder(
      plutusConstrFieldCbor(withdrawalOrder.history.payloadCbor, [0, 1]),
    );
    return {
      eventIdHex: built.metadata.withdrawalEventIdCbor,
      inclusionTime: built.metadata.inclusionTime,
      infoCbor,
      lockedLovelace: built.metadata.lockedLovelace,
    };
  };

  const finalizeBlockOnL1 = async (input: {
    readonly deposits: readonly {
      readonly eventIdHex: string;
      readonly infoCbor: string;
    }[];
    readonly withdrawals: readonly {
      readonly eventIdHex: string;
      readonly infoCbor: string;
      readonly validity?: WithdrawalValidity;
    }[];
    readonly endTimeMs: bigint;
  }) => {
    const depositEntries = input.deposits.map(
      (d) => [d.eventIdHex, d.infoCbor] as const,
    );
    const withdrawalEntries = input.withdrawals.map((w) => {
      const info =
        w.validity === undefined || w.validity === "WithdrawalIsValid"
          ? w.infoCbor
          : aikenSerialisedPlutusDataCborPreservingMapOrder(
              replacePlutusConstrFieldCbor(
                w.infoCbor,
                [2],
                Data.to(w.validity, WithdrawalValidity),
              ),
            );
      return [w.eventIdHex, info] as const;
    });

    const depositsRoot =
      depositEntries.length === 0
        ? await Effect.runPromise(
            commitCountedRootProgram({
              domain: "DepositsRootDomain",
              phasRoot: EMPTY_MERKLE_TREE_ROOT,
              count: 0n,
            }),
          )
        : await (async () => {
            const built = await buildPhasMembershipProof(
              depositEntries.map(([k, v]) => ({
                key: Buffer.from(k, "hex"),
                value: Buffer.from(v, "hex"),
              })),
              Buffer.from(depositEntries[0]![0], "hex"),
              Buffer.from(depositEntries[0]![1], "hex"),
            );
            return await Effect.runPromise(
              commitCountedRootProgram({
                domain: "DepositsRootDomain",
                phasRoot: built.phasRoot,
                count: built.count,
              }),
            );
          })();

    const withdrawalsRoot =
      withdrawalEntries.length === 0
        ? await Effect.runPromise(
            commitCountedRootProgram({
              domain: "WithdrawalsRootDomain",
              phasRoot: EMPTY_MERKLE_TREE_ROOT,
              count: 0n,
            }),
          )
        : await (async () => {
            const built = await buildPhasMembershipProof(
              withdrawalEntries.map(([k, v]) => ({
                key: Buffer.from(k, "hex"),
                value: Buffer.from(v, "hex"),
              })),
              Buffer.from(withdrawalEntries[0]![0], "hex"),
              Buffer.from(withdrawalEntries[0]![1], "hex"),
            );
            return await Effect.runPromise(
              commitCountedRootProgram({
                domain: "WithdrawalsRootDomain",
                phasRoot: built.phasRoot,
                count: built.count,
              }),
            );
          })();

    const header: Header = {
      prevUtxosRoot: EMPTY_MERKLE_TREE_ROOT,
      utxosRoot: EMPTY_MERKLE_TREE_ROOT,
      withdrawalsRoot,
      forcedTransactionsRoot: EMPTY_MERKLE_TREE_ROOT,
      transactionsRoot: EMPTY_MERKLE_TREE_ROOT,
      depositsRoot,
      transitionTraceRoot: EMPTY_MERKLE_TREE_ROOT,
      eventToStepRoot: EMPTY_MERKLE_TREE_ROOT,
      validationTracesRoot: EMPTY_MERKLE_TREE_ROOT,
      withdrawalCount: BigInt(withdrawalEntries.length),
      forcedTransactionCount: 0n,
      l2TransactionCount: 0n,
      depositCount: BigInt(depositEntries.length),
      totalEventCount: BigInt(depositEntries.length + withdrawalEntries.length),
      transitionStepCount: 0n,
      validationTraceCount: 0n,
      startTime: input.endTimeMs - 1_000n,
      endTime: input.endTimeMs,
      blockSlot: 0n,
      expectedNetworkId: 0n,
      minFeeA: 0n,
      minFeeB: 0n,
      prevHeaderHash: "00".repeat(28),
      operatorVkey: "11".repeat(28),
      protocolVersion: 1n,
    };
    const headerHash = await Effect.runPromise(hashBlockHeader(header));

    // Mint StateQueue confirmed-state UTxO (root node) with end_time >= inclusion_time
    // AND SettlementDatum UTxO carrying (settlementPolicy, headerHash)
    const stateQueueUnit = `${stateQueuePolicy}${STATE_QUEUE_ROOT_ASSET_NAME}`;
    const confirmedState: ConfirmedState = {
      headerHash,
      prevHeaderHash: header.prevHeaderHash,
      utxoRoot: header.utxosRoot,
      startTime: header.startTime,
      endTime: header.endTime,
      protocolVersion: header.protocolVersion,
    };
    const confirmedNodeDatum: LinkedListNodeView = {
      key: "Empty",
      next: "Empty",
      data: castConfirmedStateToData(
        confirmedState,
      ) as LinkedListNodeView["data"],
    };
    const settlementUnit = toUnit(settlementPolicy, headerHash);
    const settlementDatum: SDKStateQueue.SettlementDatum = {
      deposits_root: depositsRoot,
      withdrawals_root: withdrawalsRoot,
      transactions_root: EMPTY_MERKLE_TREE_ROOT,
      forced_transactions_root: EMPTY_MERKLE_TREE_ROOT,
      resolution_claim: null,
    };
    // Spend any existing state-queue confirmed node first so there's always 1 confirmed node
    const existingSq = await operator.utxosAt(stateQueueAddress);
    let tx = operator
      .newTx()
      .collectFrom([...(await funding()), ...existingSq])
      .attach.SpendingValidator(stateQueueScript)
      .attach.MintingPolicy(stateQueueScript)
      .attach.MintingPolicy(settlementScript);
    if (existingSq.length === 0) {
      tx = tx.mintAssets({ [stateQueueUnit]: 1n });
    }
    tx = tx
      .mintAssets({ [settlementUnit]: 1n })
      .pay.ToContract(
        stateQueueAddress,
        {
          kind: "inline",
          value: encodeLinkedListNodeView(confirmedNodeDatum),
        },
        { lovelace: 5_000_000n, [stateQueueUnit]: 1n },
      )
      .pay.ToContract(
        settlementAddress,
        {
          kind: "inline",
          value: Data.to(settlementDatum, SDKStateQueue.SettlementDatum),
        },
        { lovelace: 5_000_000n, [settlementUnit]: 1n },
      );
    await submit(
      await tx.complete({ coinSelection: false, localUPLCEval: true }),
    );

    const daPayload: SDKDa.DaPayload = {
      version: 1n,
      block_body: {
        header,
        header_hash: headerHash,
        withdrawals: [...withdrawalEntries],
        forced_transactions: [],
        transactions: [],
        deposits: [...depositEntries],
        transition_trace: [],
        event_to_step: [],
        validation_traces: [],
        transaction_preimages: [],
        forced_transaction_preimages: [],
        validation_trace_witnesses: [],
        counts: {
          withdrawalCount: header.withdrawalCount,
          forcedTransactionCount: 0n,
          l2TransactionCount: 0n,
          depositCount: header.depositCount,
          totalEventCount: header.totalEventCount,
          transitionStepCount: 0n,
          validationTraceCount: 0n,
        },
      },
    } as unknown as SDKDa.DaPayload;
    const daPayloadCbor = SDKDa.encodeDaPayload(daPayload);
    const daPayloadPath = join(dir, `da-${headerHash.slice(0, 8)}.cbor`);
    writeFileSync(daPayloadPath, daPayloadCbor);

    const buildDepositProof = async (depEventIdHex: string) => {
      const info = depositEntries.find(([k]) => k === depEventIdHex)![1];
      return buildPhasMembershipProof(
        depositEntries.map(([k, v]) => ({
          key: Buffer.from(k, "hex"),
          value: Buffer.from(v, "hex"),
        })),
        Buffer.from(depEventIdHex, "hex"),
        Buffer.from(info, "hex"),
      );
    };
    const buildWithdrawalProof = async (wdEventIdHex: string) => {
      const info = withdrawalEntries.find(([k]) => k === wdEventIdHex)![1];
      return buildPhasMembershipProof(
        withdrawalEntries.map(([k, v]) => ({
          key: Buffer.from(k, "hex"),
          value: Buffer.from(v, "hex"),
        })),
        Buffer.from(wdEventIdHex, "hex"),
        Buffer.from(info, "hex"),
      );
    };

    return {
      headerHash,
      depositsRoot,
      withdrawalsRoot,
      daPayloadPath,
      buildDepositProof,
      buildWithdrawalProof,
    };
  };

  const runClaim = async (
    extraArgs: readonly string[],
    node?: UserNode,
  ): Promise<{
    readonly code: number;
    readonly stdout: string;
    readonly stderr: string;
  }> => {
    const out: string[] = [];
    const err: string[] = [];
    const deps: UserCliDeps = {
      env: {},
      stdout: (t) => out.push(t),
      stderr: (t) => err.push(t),
      homeDir: dir,
      now: () => emulator.now(),
      sleep: async () => {},
      // Answer Kupo GET /patterns/{address} as covered so we exercise real Kupo checks!
      fetch: async (input) => {
        const url = String(input);
        if (url.includes("/patterns/")) {
          return new Response(JSON.stringify(["*"]), {
            status: 200,
            headers: { "content-type": "application/json" },
          });
        }
        throw new Error(`Unexpected fetch ${url}`);
      },
      openL1View: async ({ network, seedPhrase }) => {
        const lucid = await Lucid(emulator, network, { slotConfig });
        if (seedPhrase !== undefined) lucid.selectWallet.fromSeed(seedPhrase);
        return { lucid, indexedSlot: async () => emulator.slot };
      },
      connectNode: async () => {
        if (!node) throw new Error("No node configured in test");
        return node;
      },
      connectL2: async () => {
        throw new Error("Unused");
      },
    };
    const code = await runUserCli(
      [
        "claim-payout",
        ...extraArgs,
        "--manifest",
        manifestPath,
        "--l1",
        "kupmios",
        "--kupo-url",
        "http://127.0.0.1:9",
        "--ogmios-url",
        "http://127.0.0.1:9",
        "--wallet-seed-phrase-file",
        seedFile,
        "--json",
      ],
      deps,
    );
    return { code, stdout: out.join(""), stderr: err.join("") };
  };

  return {
    dir,
    emulator,
    userLucid,
    recipient,
    refundTarget,
    hubPolicy,
    reserve,
    admitDeposit,
    admitWithdrawal,
    finalizeBlockOnL1,
    runClaim,
  };
};

export const sumLovelaceAt = async (
  lucid: LucidEvolution,
  address: string,
): Promise<bigint> =>
  (await lucid.utxosAt(address)).reduce(
    (sum, u) => sum + (u.assets.lovelace ?? 0n),
    0n,
  );
