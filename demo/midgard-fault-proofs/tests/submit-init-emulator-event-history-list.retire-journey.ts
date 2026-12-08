import { inspect } from "node:util";

import {
  ConfirmedState,
  EMPTY_MERKLE_TREE_ROOT,
  ReserveObserverRedeemer,
} from "@al-ft/midgard-sdk/core";
import { SettlementDatum } from "@al-ft/midgard-sdk/state-queue";
import {
  addressDataToBech32,
  assetsToValue,
  type EventHistoryBatchAction,
  EventHistoryNode,
  EventHistoryObserve,
  type EventHistoryPayload,
  EventHistoryRetirementArgs,
  eventHistoryRetirementOperation,
  type EventHistoryWitness,
  fetchEventHistoryWitness,
  valueToAssets,
} from "@al-ft/midgard-sdk/users";
import {
  Constr,
  credentialToAddress,
  Data,
  fromText,
  type RedeemerContext,
  toUnit,
  validatorToScriptHash,
} from "@lucid-evolution/lucid";
import { expect } from "vitest";

import {
  buildRetirementProofMaterial,
  outRefKey,
  pureAdaCandidates,
} from "./submit-init-emulator-event-history-list.retire-proof.js";
import {
  awaitProtection,
  type RetirementFault,
  setup,
} from "./submit-init-emulator-event-history-list.setup.js";
import { inputAt, referenceAt } from "./support/emulator/history-pair.index.js";

export const retireJourney = async (
  h: Awaited<ReturnType<typeof setup>>,
  present: Extract<EventHistoryWitness, { kind: "Present" }>,
  payload: EventHistoryPayload,
  mode: "settle" | "refund",
  branchLevels: number,
  retirementFault?: RetirementFault,
) => {
  const deposit = "DepositPayload" in payload;
  const { counted, membership } = await buildRetirementProofMaterial(
    h.originalId,
    payload,
    mode,
    branchLevels,
  );
  const retirementScript = h.applied.retirement.validator;
  const retirementHash = validatorToScriptHash(retirementScript);
  const retirementReward = h.applied.retirement.rewardAddress;
  const confirmedUnit = toUnit(
    h.hubPolicy,
    fromText(
      retirementFault === "wrong-confirmed-token"
        ? "FAKE_CONFIRMED_STATE"
        : "MIDGARD_CONFIRMED_STATE",
    ),
  );
  const settlementUnit = toUnit(
    h.hubPolicy,
    fromText("event-history-settlement"),
  );
  if (
    present.anchor.node.payload === "RootContent" ||
    !("Order" in present.anchor.node.payload)
  )
    throw new Error("Missing order facts");
  const facts = present.anchor.node.payload.Order.facts;
  const confirmed = Data.from(
    Data.to(
      {
        headerHash: "01".repeat(28),
        prevHeaderHash: "02".repeat(28),
        utxoRoot: EMPTY_MERKLE_TREE_ROOT,
        startTime: 0n,
        endTime:
          facts.inclusion_time -
          (retirementFault === "before-inclusion" ? 1n : 0n),
        protocolVersion: 1n,
      },
      ConfirmedState,
    ),
  );
  const rootDatum = Data.to(
    new Constr(0, [new Constr(0, [confirmed]), new Constr(1, [])]),
  );
  const settlementDatum = Data.to(
    {
      deposits_root: counted.root,
      withdrawals_root: counted.root,
      forced_transactions_root: EMPTY_MERKLE_TREE_ROOT,
      transactions_root: EMPTY_MERKLE_TREE_ROOT,
      resolution_claim: null,
    },
    SettlementDatum,
  );
  await h.submit(
    "publish-settlement-authority",
    await h.lucid
      .newTx()
      .collectFrom(await h.funding())
      .mintAssets({ [confirmedUnit]: 1n, [settlementUnit]: 1n })
      .attach.MintingPolicy(h.issuer)
      .register.Stake(retirementReward)
      .register.Stake(h.reserveObserverReward, Data.void())
      .attach.CertificateValidator(h.reserveObserverScript)
      .pay.ToContract(
        h.hubAddress,
        { kind: "inline", value: rootDatum },
        { lovelace: 5_000_000n, [confirmedUnit]: 1n },
      )
      .pay.ToContract(
        h.hubAddress,
        { kind: "inline", value: settlementDatum },
        { lovelace: 5_000_000n, [settlementUnit]: 1n },
      )
      .pay.ToAddressWithData(
        h.hubAddress,
        undefined,
        { lovelace: 20_000_000n },
        retirementScript,
      )
      .complete({ coinSelection: false, localUPLCEval: true }),
  );
  const authorityUtxos = await h.lucid.utxosAt(h.hubAddress);
  const confirmedRef = authorityUtxos.find(
    (u) => u.assets[confirmedUnit] === 1n,
  )!;
  const settlementRef = authorityUtxos.find(
    (u) => u.assets[settlementUnit] === 1n,
  )!;
  const retirementRef = authorityUtxos.find(
    (u) =>
      u.scriptRef != null &&
      validatorToScriptHash(u.scriptRef) === retirementHash,
  )!;
  expect(retirementRef).toBeDefined();
  const allNodes = await h.lucid.utxosAt(h.applied.address);
  const predecessor = allNodes.find(
    (u) =>
      u.datum != null && Data.from(u.datum, EventHistoryNode).next === h.key,
  )!;
  const beforeRoot = Data.from(predecessor.datum!, EventHistoryNode);
  // Match production retirement funding: create genuine disposable ADA inputs
  // and leave unrelated native assets outside both fee and collateral selection.
  await h.submit(
    "prepare-disposable-retirement-funding",
    await h.lucid
      .newTx()
      .collectFrom(await h.funding())
      .pay.ToAddress(h.wallet.address, { lovelace: 150_000_000n })
      .pay.ToAddress(h.wallet.address, { lovelace: 20_000_000n })
      .complete({ coinSelection: false, localUPLCEval: true }),
  );
  const walletBeforeRetirement = await h.lucid.utxosAt(h.wallet.address);
  const targetAssets =
    !deposit && mode === "settle"
      ? valueToAssets(payload.WithdrawalPayload.event.info.body.l2_value)
      : undefined;
  const neededNonAdaUnits = new Set(
    Object.keys(targetAssets ?? {}).filter((u) => u !== "lovelace"),
  );
  const targetTokenInputs =
    neededNonAdaUnits.size === 0
      ? []
      : walletBeforeRetirement.filter((utxo) =>
          Object.keys(utxo.assets).some((unit) => neededNonAdaUnits.has(unit)),
        );
  const unrelatedTokenInputs = walletBeforeRetirement.filter(
    (utxo) =>
      !targetTokenInputs.some((t) => outRefKey(t) === outRefKey(utxo)) &&
      Object.keys(utxo.assets).some((unit) => unit !== "lovelace"),
  );
  awaitProtection(
    h.emulator,
    beforeRoot.protected_until > present.anchor.node.protected_until
      ? beforeRoot.protected_until
      : present.anchor.node.protected_until,
  );
  const b = h.bounds();
  const continued = {
    ...beforeRoot,
    next: present.anchor.node.next,
    protected_until: b.protectedUntil,
  };
  const refs = [
    h.hub,
    h.script,
    confirmedRef,
    settlementRef,
    retirementRef,
    ...(present.retainedDataUtxo === undefined
      ? []
      : [present.retainedDataUtxo]),
  ];
  const fundingExclusions = [
    predecessor,
    present.anchor.utxo,
    h.eventNonce,
    h.predecessorNonce,
    ...targetTokenInputs,
    ...refs,
  ];
  const adaPool = pureAdaCandidates(walletBeforeRetirement, fundingExclusions);
  const feeInput = adaPool[0]!;
  const collateralInputs = adaPool.slice(1);
  expect(feeInput).toBeDefined();
  expect(Object.keys(feeInput.assets)).toEqual(["lovelace"]);
  expect(collateralInputs.length).toBeGreaterThan(0);
  for (const utxo of collateralInputs)
    expect(Object.keys(utxo.assets)).toEqual(["lovelace"]);

  const actionFor = (ctx: RedeemerContext): EventHistoryBatchAction => {
    const segments = [
      {
        predecessor_input_index: inputAt(ctx, predecessor),
        predecessor_output_index: 0n,
        removed_input_indices: [inputAt(ctx, present.anchor.utxo)],
      },
    ];
    const externalReferenceIndex =
      present.retainedDataUtxo === undefined
        ? null
        : referenceAt(ctx, present.retainedDataUtxo);
    if (deposit) {
      return {
        AbsorbDeposits: {
          confirmed_reference_index: referenceAt(ctx, confirmedRef),
          segments,
          items: [
            {
              settlement_reference_index: referenceAt(ctx, settlementRef),
              external_reference_index: externalReferenceIndex,
              structural_refund_output_index: 2n,
              membership,
            },
          ],
          consolidated_reserve_output_index: 1n,
        },
      };
    }
    return {
      SettleWithdrawals: {
        confirmed_reference_index: referenceAt(ctx, confirmedRef),
        segments,
        items: [
          {
            funds_output_index: 1n,
            settlement_reference_index: referenceAt(ctx, settlementRef),
            external_reference_index: externalReferenceIndex,
            membership,
            purpose:
              mode === "settle"
                ? "DirectPayout"
                : {
                    RefundInvalid: {
                      validity: "IncorrectWithdrawalSignature",
                    },
                  },
          },
        ],
      },
    };
  };

  let tx = h.lucid
    .newTx()
    .collectFrom([feeInput, ...targetTokenInputs])
    .collectFrom([predecessor], (ctx) => Data.to(inputAt(ctx, predecessor)))
    .collectFrom([present.anchor.utxo], (ctx) =>
      Data.to(inputAt(ctx, present.anchor.utxo)),
    )
    .readFrom(refs)
    .mintAssets({ [toUnit(h.applied.policyId, h.key)]: -1n }, Data.void())
    .withdraw(h.applied.rewardAddress, 0n, (ctx) =>
      Data.to(
        {
          Apply: {
            hub_reference_index: referenceAt(ctx, h.hub),
            operation: eventHistoryRetirementOperation(actionFor(ctx)),
          },
        },
        EventHistoryObserve,
      ),
    )
    .withdraw(retirementReward, 0n, (ctx) =>
      Data.to(
        {
          hub_reference_index: referenceAt(ctx, h.hub),
          action: actionFor(ctx),
        },
        EventHistoryRetirementArgs,
      ),
    )
    .pay.ToContract(
      h.applied.address,
      { kind: "inline", value: Data.to(continued, EventHistoryNode) },
      predecessor.assets,
    )
    .validFrom(b.lower)
    .validTo(b.validTo);
  const { [toUnit(h.applied.policyId, h.key)]: historyNft, ...originalAssets } =
    present.anchor.utxo.assets;
  expect(historyNft).toBe(1n);
  originalAssets.lovelace -= facts.structural_lovelace;
  if (deposit) {
    tx = tx.pay
      .ToAddress(h.hubAddress, originalAssets)
      .pay.ToAddress(
        credentialToAddress("Custom", { type: "Key", hash: h.owner }),
        { lovelace: facts.structural_lovelace },
      );
  } else if (mode === "refund") {
    tx = tx.pay.ToAddress(h.wallet.address, {
      lovelace: present.anchor.utxo.assets.lovelace,
    });
  } else {
    const body = payload.WithdrawalPayload.event.info.body;
    const recipientAddress = addressDataToBech32("Custom", body.l1_address);
    const l1Datum = body.l1_datum;
    if (l1Datum === "NoDatum") {
      tx = tx.pay.ToAddress(recipientAddress, targetAssets!);
    } else if ("InlineDatum" in l1Datum) {
      tx = tx.pay.ToAddressWithData(
        recipientAddress,
        { kind: "inline", value: Data.to(l1Datum.InlineDatum.data) },
        targetAssets!,
      );
    } else {
      tx = tx.pay.ToAddressWithData(
        recipientAddress,
        { kind: "hash", value: l1Datum.DatumHash.hash },
        targetAssets!,
      );
    }
    const deficitAssets: Record<string, bigint> = {};
    for (const [unit, qty] of Object.entries(targetAssets!)) {
      const orig = originalAssets[unit] ?? 0n;
      if (qty > orig) deficitAssets[unit] = qty - orig;
    }
    if (Object.keys(deficitAssets).length > 0) {
      tx = tx
        .withdraw(h.reserveObserverReward, 0n, (ctx) =>
          Data.to(
            {
              DirectWithdrawal: {
                hub_ref_input_index: referenceAt(ctx, h.hub),
                authorized_deficit: assetsToValue(deficitAssets),
                reserve_output_indices: [],
              },
            },
            ReserveObserverRedeemer,
          ),
        )
        .attach.WithdrawalValidator(h.reserveObserverScript);
    }
  }
  if (retirementFault !== undefined) {
    const refusal = await tx
      .complete({
        coinSelection: false,
        localUPLCEval: true,
        presetWalletInputs: [...collateralInputs],
      })
      .then(
        () => undefined,
        (error: unknown) => error,
      );
    expect(inspect(refusal, { depth: 10 })).toMatch(/failed script execution/);
    const expectedUnspent = [
      present.anchor.utxo,
      predecessor,
      settlementRef,
      confirmedRef,
      ...(present.retainedDataUtxo === undefined
        ? []
        : [present.retainedDataUtxo]),
      feeInput,
      ...unrelatedTokenInputs,
    ];
    for (const utxo of expectedUnspent)
      expect((await h.lucid.utxosByOutRef([utxo]))[0]).toEqual(utxo);
    return;
  }
  const retirementTxHash = await h.submit(
    mode === "refund" ? "refund-and-unlink" : "settle-and-unlink",
    await tx
      .complete({
        coinSelection: false,
        localUPLCEval: true,
        presetWalletInputs: [...collateralInputs],
      })
      .catch((error: unknown) => {
        throw new Error(
          `Retirement completion: ${inspect(error, { depth: 10 })}`,
        );
      }),
  );
  for (const untouched of unrelatedTokenInputs)
    expect((await h.lucid.utxosByOutRef([untouched]))[0]).toEqual(untouched);
  const [fundsOutput] = await h.lucid.utxosByOutRef([
    { txHash: retirementTxHash, outputIndex: 1 },
  ]);
  expect(fundsOutput?.assets).toEqual(
    deposit || mode === "refund" ? originalAssets : targetAssets!,
  );
  const absence = await fetchEventHistoryWitness(
    h.lucid,
    {
      policyId: h.applied.policyId,
      address: h.applied.address,
      retentionAddress: h.applied.retention.address,
      inlineLimitBytes: 512n,
    },
    h.originalId,
  );
  expect(absence.kind).toBe("Absent");
  if (present.retainedDataUtxo !== undefined) {
    await h.submit(
      "reclaim-retired-data",
      await h.lucid
        .newTx()
        .collectFrom([present.retainedDataUtxo], (ctx) =>
          Data.to(
            new Constr(0, [
              referenceAt(ctx, absence.anchor.utxo),
              referenceAt(ctx, h.hub),
            ]),
          ),
        )
        .readFrom([absence.anchor.utxo, h.hub])
        .attach.SpendingValidator(h.applied.retention.validator)
        .addSignerKey(h.owner)
        .complete({ localUPLCEval: true }),
    );
    expect(
      await h.lucid.utxosByOutRef([present.retainedDataUtxo]),
    ).toHaveLength(0);
  }
  for (const untouched of unrelatedTokenInputs)
    expect((await h.lucid.utxosByOutRef([untouched]))[0]).toEqual(untouched);
};
