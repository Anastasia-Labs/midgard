import { aikenSerialisedPlutusDataCbor } from "@al-ft/midgard-core/plutus-data-cbor";
import {
  buildCountedRoot,
  keyValuePhasProof,
} from "@al-ft/midgard-fault-proofs/transition-trace/phas";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import * as SDKUsers from "@al-ft/midgard-sdk/users";
import {
  Constr,
  credentialToAddress,
  Data,
  Emulator,
  generateEmulatorAccount,
  getAddressDetails,
  Lucid as makeLucid,
  scriptHashToCredential,
  toUnit,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { loadRealMidgardContractsForTest } from "./helpers/real-midgard-contracts.js";
import {
  makeSeededScriptAccount,
  registerZeroRewardScript,
} from "./reserve-payout-builders.make-reserve-payout-builder-fixture.js";
import { EMULATOR_PROTOCOL_PARAMETERS } from "./reserve-payout-builders.submit-with-wallet.js";

const idCborOf = (id: SDK.OutputReference): Buffer =>
  Buffer.from(
    aikenSerialisedPlutusDataCbor(Data.to(id, SDK.OutputReference)),
    "hex",
  );

const mkOrderDatum = (input: {
  key: string;
  next: string | null;
  eventId: SDK.OutputReference;
  inclusionTime: bigint;
  structuralLovelace: bigint;
  owner: string;
  payload: SDKUsers.EventHistoryPayload;
}) =>
  Data.to(
    {
      position: { Key: [input.key] },
      next: input.next,
      protected_until: 0n,
      payload: {
        Order: {
          facts: {
            event_id: input.eventId,
            inclusion_time: input.inclusionTime,
            structural_lovelace: input.structuralLovelace,
            structural_refund_key: input.owner,
            location: { Inline: { payload: input.payload } },
          },
        },
      },
    },
    SDKUsers.EventHistoryNode,
  );

const mkListAccounts = <T extends { readonly key: string }>(
  items: readonly T[],
  policyId: string,
  address: string,
  buildNode: (
    item: T,
    idx: number,
    next: string | null,
  ) => Readonly<{ datum: string; lovelace: bigint }>,
) => [
  makeSeededScriptAccount({
    address,
    assets: { lovelace: 3_000_000n, [policyId]: 1n },
    inlineDatum: Data.to(
      {
        position: "Root",
        next: items[0]!.key,
        protected_until: 0n,
        payload: "RootContent",
      },
      SDKUsers.EventHistoryNode,
    ),
  }),
  ...items.map((item, idx) => {
    const { datum, lovelace } = buildNode(
      item,
      idx,
      idx + 1 < items.length ? items[idx + 1]!.key : null,
    );
    return makeSeededScriptAccount({
      address,
      assets: { lovelace, [toUnit(policyId, item.key)]: 1n },
      inlineDatum: datum,
    });
  }),
];

export const mkBatchProof = async (
  domain: SDK.RootDomain,
  tree: Awaited<ReturnType<typeof buildCountedRoot>>,
  keyCbor: Buffer,
  valCbor: Buffer,
): Promise<SDK.RawRootMembershipProof> => ({
  domain,
  root: tree.root,
  phas_root: tree.phasRoot,
  count: tree.count,
  key: keyCbor.toString("hex"),
  value: valCbor.toString("hex"),
  proof: await keyValuePhasProof(
    { ...tree, root: tree.phasRoot },
    keyCbor,
    valCbor,
  ),
});

export const setupMultiSegmentBatchFixture = async () => {
  const operator = generateEmulatorAccount({ lovelace: 40_000_000_000n });
  const refundRecipient = generateEmulatorAccount({ lovelace: 2_000_000n });
  const beneficiaries = Array.from({ length: 6 }, () =>
    generateEmulatorAccount({ lovelace: 2_000_000n }),
  );
  const contracts = await loadRealMidgardContractsForTest({
    txHash: "00".repeat(32),
    outputIndex: 0,
  });
  const history = SDKUsers.requireEventHistoryContracts(contracts);
  const owner = getAddressDetails(operator.address).paymentCredential!.hash;
  const refundAddr = await Effect.runPromise(
    SDK.addressDataFromBech32(refundRecipient.address),
  );
  const benAddrs = await Promise.all(
    beneficiaries.map((b) =>
      Effect.runPromise(SDK.addressDataFromBech32(b.address)),
    ),
  );

  // 11 deposits: 10 confirmed across 2 blocks + 1 interleaved unconfirmed node at index 5.
  const rawDeposits = await Promise.all(
    Array.from({ length: 11 }, async (_, i) => {
      const id: SDK.OutputReference = {
        transactionId: (0x10 + i).toString(16).padStart(64, "1"),
        outputIndex: BigInt(i),
      };
      const event: SDK.DepositEvent = {
        id,
        info: { l2_address: refundAddr, l2_network_id: 0n, l2_datum: null },
      };
      return {
        key: await Effect.runPromise(SDKUsers.eventHistoryKey(id)),
        event,
        idCbor: idCborOf(id),
        infoCbor: Buffer.from(
          aikenSerialisedPlutusDataCbor(Data.to(event.info, SDK.DepositInfo)),
          "hex",
        ),
        structuralLovelace: i % 2 === 0 ? 2_000_000n : 0n,
      };
    }),
  );
  rawDeposits.sort((a, b) => (a.key < b.key ? -1 : a.key > b.key ? 1 : 0));
  const unconfirmedDepIdx = 5;
  const confirmedDeps = rawDeposits.filter((_, i) => i !== unconfirmedDepIdx);
  const [depBlock1, depBlock2] = [
    confirmedDeps.slice(0, 5),
    confirmedDeps.slice(5, 10),
  ];

  // 8 withdrawals: 6 valid + 1 invalid across 2 blocks + 1 interleaved unconfirmed node at index 3.
  const rawWds = await Promise.all(
    Array.from({ length: 8 }, async (_, i) => {
      const id: SDK.OutputReference = {
        transactionId: (0x50 + i).toString(16).padStart(64, "2"),
        outputIndex: BigInt(i),
      };
      return {
        id,
        key: await Effect.runPromise(SDKUsers.eventHistoryKey(id)),
      };
    }),
  );
  rawWds.sort((a, b) => (a.key < b.key ? -1 : a.key > b.key ? 1 : 0));
  const unconfirmedWdIdx = 3;
  const invalidWdIdx = 6;
  let validSlot = 0;
  const preparedWds = rawWds.map((w, idx) => {
    const isUnconfirmed = idx === unconfirmedWdIdx;
    const isInvalid = idx === invalidWdIdx;
    const benIdx = !isUnconfirmed && !isInvalid ? validSlot++ : 0;
    const event: SDK.WithdrawalEvent = {
      id: w.id,
      info: {
        body: {
          l2_outref: {
            transactionId: (0x80 + idx).toString(16).padStart(64, "3"),
            outputIndex: BigInt(idx),
          },
          l2_owner: "44".repeat(28),
          l2_value: SDKUsers.assetsToValue({ lovelace: 8_000_000n }),
          l1_address: benAddrs[benIdx]!,
          l1_datum: "NoDatum",
        },
        signature: ["01", "02"],
        validity: "WithdrawalIsValid",
      },
    };
    const settlementInfo: SDK.WithdrawalInfo = isInvalid
      ? { ...event.info, validity: "IncorrectWithdrawalSignature" }
      : event.info;
    return {
      key: w.key,
      event,
      isUnconfirmed,
      isInvalid,
      lockedLovelace: isInvalid || isUnconfirmed ? 4_000_000n : 3_000_000n,
      idCbor: idCborOf(w.id),
      settlementInfoCbor: Buffer.from(
        aikenSerialisedPlutusDataCbor(
          Data.to(settlementInfo, SDK.WithdrawalInfo),
        ),
        "hex",
      ),
    };
  });
  const confirmedWds = preparedWds.filter((w) => !w.isUnconfirmed);
  const [wdBlock1, wdBlock2] = [
    confirmedWds.slice(0, 4),
    confirmedWds.slice(4, 7),
  ];

  const [depTree1, depTree2, wdTree1, wdTree2] = await Promise.all([
    buildCountedRoot(
      SDK.ROOT_DOMAINS.deposits,
      depBlock1.map((d) => ({ key: d.idCbor, value: d.infoCbor })),
    ),
    buildCountedRoot(
      SDK.ROOT_DOMAINS.deposits,
      depBlock2.map((d) => ({ key: d.idCbor, value: d.infoCbor })),
    ),
    buildCountedRoot(
      SDK.ROOT_DOMAINS.withdrawals,
      wdBlock1.map((w) => ({ key: w.idCbor, value: w.settlementInfoCbor })),
    ),
    buildCountedRoot(
      SDK.ROOT_DOMAINS.withdrawals,
      wdBlock2.map((w) => ({ key: w.idCbor, value: w.settlementInfoCbor })),
    ),
  ]);

  const hubDatum = await Effect.runPromise(SDK.makeHubOracleDatum(contracts));
  const hubAddr = credentialToAddress(
    "Custom",
    scriptHashToCredential(contracts.hubOracle.policyId),
  );
  const hubUnit = toUnit(
    contracts.hubOracle.policyId,
    SDK.HUB_ORACLE_ASSET_NAME,
  );
  const setUnit1 = toUnit(contracts.settlement.policyId, "aa");
  const setUnit2 = toUnit(contracts.settlement.policyId, "bb");
  const confirmedDatum = Data.to(
    new Constr(0, [
      new Constr(0, [
        Data.from(
          Data.to(
            {
              headerHash: "01".repeat(28),
              prevHeaderHash: "02".repeat(28),
              utxoRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
              startTime: 0n,
              endTime: 10n,
              protocolVersion: 1n,
            },
            SDK.ConfirmedState,
          ),
        ),
      ]),
      new Constr(1, []),
    ]),
  );
  const publishedRefs = [
    ["deposit spending", contracts.deposit.spendingScript],
    ["withdrawal spending", contracts.withdrawal.spendingScript],
    ["reserve spending", contracts.reserve.spendingScript],
    ["reserve observer", contracts.reserve.withdrawalScript],
    ["deposit history retirement", history.deposit.retirement.withdrawalScript],
    [
      "withdrawal history retirement",
      history.withdrawal.retirement.withdrawalScript,
    ],
  ] as const;

  const emulator = new Emulator(
    [
      operator,
      refundRecipient,
      ...beneficiaries,
      makeSeededScriptAccount({
        address: operator.address,
        assets: { lovelace: 30_000_000n },
      }),
      makeSeededScriptAccount({
        address: operator.address,
        assets: { lovelace: 31_000_000n },
      }),
      ...publishedRefs.map(([name, script]) =>
        makeSeededScriptAccount({
          address: operator.address,
          assets: {
            lovelace: 3_000_000n,
            [SDKStateQueue.referenceScriptAuthUnit(
              contracts.referenceScriptAuth.policyId,
              name,
            )]: 1n,
          },
          scriptRef: script,
        }),
      ),
      makeSeededScriptAccount({
        address: hubAddr,
        assets: { lovelace: 3_000_000n, [hubUnit]: 1n },
        inlineDatum: Data.to(hubDatum, SDK.HubOracleDatum),
      }),
      makeSeededScriptAccount({
        address: contracts.stateQueue.spendingScriptAddress,
        assets: {
          lovelace: 3_000_000n,
          [contracts.stateQueue.policyId +
          SDKStateQueue.STATE_QUEUE_ROOT_ASSET_NAME]: 1n,
        },
        inlineDatum: confirmedDatum,
      }),
      ...[
        [setUnit1, depTree1.root, wdTree1.root, "77".repeat(32)],
        [setUnit2, depTree2.root, wdTree2.root, "88".repeat(32)],
      ].map(([unit, dRoot, wRoot, txRoot]) =>
        makeSeededScriptAccount({
          address: contracts.settlement.spendingScriptAddress,
          assets: { lovelace: 3_000_000n, [unit!]: 1n },
          inlineDatum: Data.to(
            {
              deposits_root: dRoot!,
              withdrawals_root: wRoot!,
              forced_transactions_root: SDK.EMPTY_MERKLE_TREE_ROOT,
              transactions_root: txRoot!,
              resolution_claim: null,
            },
            SDKStateQueue.SettlementDatum,
          ),
        }),
      ),
      ...mkListAccounts(
        rawDeposits,
        contracts.deposit.policyId,
        contracts.deposit.spendingScriptAddress,
        (d, idx, next) => ({
          lovelace: 5_000_000n + d.structuralLovelace,
          datum: mkOrderDatum({
            key: d.key,
            next,
            eventId: d.event.id,
            inclusionTime: idx === unconfirmedDepIdx ? 999n : 1n,
            structuralLovelace: d.structuralLovelace,
            owner,
            payload: { DepositPayload: { event: d.event } },
          }),
        }),
      ),
      ...mkListAccounts(
        preparedWds,
        contracts.withdrawal.policyId,
        contracts.withdrawal.spendingScriptAddress,
        (w, _idx, next) => ({
          lovelace: w.lockedLovelace,
          datum: mkOrderDatum({
            key: w.key,
            next,
            eventId: w.event.id,
            inclusionTime: w.isUnconfirmed ? 999n : 1n,
            structuralLovelace: 0n,
            owner,
            payload: {
              WithdrawalPayload: {
                event: w.event,
                refund_address: refundAddr,
                refund_datum: "NoDatum",
              },
            },
          }),
        }),
      ),
    ],
    EMULATOR_PROTOCOL_PARAMETERS,
  );
  for (const s of [
    history.deposit.list.withdrawalScript,
    history.deposit.retirement.withdrawalScript,
    history.withdrawal.list.withdrawalScript,
    history.withdrawal.retirement.withdrawalScript,
    contracts.reserve.withdrawalScript,
  ]) {
    registerZeroRewardScript(emulator, s);
  }
  const lucid = await makeLucid(emulator, "Custom");
  lucid.selectWallet.fromSeed(operator.seedPhrase);
  emulator.awaitBlock(5);
  const setUtxos = await lucid.utxosAt(
    contracts.settlement.spendingScriptAddress,
  );
  const opUtxos = await lucid.utxosAt(operator.address);
  return {
    lucid,
    emulator,
    contracts,
    history,
    beneficiaries,
    refundRecipient,
    depBlock1,
    depBlock2,
    depTree1,
    depTree2,
    wdBlock1,
    wdBlock2,
    wdTree1,
    wdTree2,
    unconfirmedDepKey: rawDeposits[unconfirmedDepIdx]!.key,
    unconfirmedWdKey: preparedWds[unconfirmedWdIdx]!.key,
    setRef1: setUtxos.find((u) => u.assets[setUnit1] === 1n)!,
    setRef2: setUtxos.find((u) => u.assets[setUnit2] === 1n)!,
    opUtxos,
    refByScript: (script: string) =>
      opUtxos.find((u) => u.scriptRef?.script === script)!,
  };
};
