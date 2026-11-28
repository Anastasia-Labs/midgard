/** Real list initialization/admission for complete fabricated-family fixtures. */

import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKFraudProof from "@al-ft/midgard-sdk/fraud-proof";
import * as SDKUsers from "@al-ft/midgard-sdk/users";
import {
  type Assets,
  Data,
  type TxSignBuilder,
  type TxSigned,
  type UTxO,
} from "@lucid-evolution/lucid";
import { expect } from "vitest";

import { type makeFaultProofEmulatorHarness } from "./harness.js";
import { inputAt, same } from "./history-pair.js";
import { measureCompleteSignedTransaction } from "./measurement.js";
import { EMULATOR_PROTOCOL_PARAMETERS } from "./protocol-parameters.js";
import { headerCommitValidFrom } from "./setup-tx.js";

/**
 * Header lead for a block that commits a family-history admission: the widest
 * one the setup's init transaction admits (valid from 60 s before the current
 * slot until the header start, within the maximum validity range, less one
 * slot of rounding). `admit` must land before
 * `endTime + 1 - EVENT_WAIT_DURATION_MS`, after the setup transactions that
 * precede it, so the compiled profile's event wait has to fit inside it.
 */
export const FAMILY_HISTORY_HEADER_LEAD_MS =
  Number(SDK.MAX_VALIDITY_RANGE_LENGTH_MS) - 61_000;

/**
 * Admission lands an event wait before the end of the header it is admitted
 * for, which can be earlier than the commit's lower bound
 * (`headerCommitValidFrom`). A caller waits here, on the header it actually
 * commits next, before committing it.
 */
export const awaitHeaderCommitWindow = (
  emulator: { now(): number; awaitSlot(slots: number): void },
  header: SDK.Header,
): void => {
  const commitValidFrom = Number(headerCommitValidFrom(header));
  if (emulator.now() < commitValidFrom)
    emulator.awaitSlot(Math.ceil((commitValidFrom - emulator.now()) / 1000));
};

export const recordFamilyTransaction = (_label: string, signed: TxSigned) => {
  const transactionCbor = signed.toCBOR();
  const measurement = measureCompleteSignedTransaction(transactionCbor);
  expect(measurement.completeSignedBytes).toBeLessThanOrEqual(
    EMULATOR_PROTOCOL_PARAMETERS.maxTxSize,
  );
  expect(measurement.executionMemory).toBeLessThanOrEqual(
    EMULATOR_PROTOCOL_PARAMETERS.maxTxExMem,
  );
  expect(measurement.executionSteps).toBeLessThanOrEqual(
    EMULATOR_PROTOCOL_PARAMETERS.maxTxExSteps,
  );
};

type Harness = Awaited<ReturnType<typeof makeFaultProofEmulatorHarness>>;
export const prepareFamilyHistory = async (
  h: Harness,
  bounds: SDKUsers.EventHistoryPayloadBounds = {
    inlineLimitBytes: 512n,
    maxPayloadBytes: 5000n,
    maxPayloadNodes: 512n,
  },
) => {
  const lucid = h.proverLucid;
  h.proverSigner.selectWallet(lucid);
  const submit = async (_label: string, unsigned: TxSignBuilder) => {
    const signed = await unsigned.sign.withWallet().complete();
    const transactionCbor = signed.toCBOR();
    const measurement = measureCompleteSignedTransaction(transactionCbor);
    expect(measurement.completeSignedBytes).toBeLessThanOrEqual(
      EMULATOR_PROTOCOL_PARAMETERS.maxTxSize,
    );
    expect(measurement.executionMemory).toBeLessThanOrEqual(
      EMULATOR_PROTOCOL_PARAMETERS.maxTxExMem,
    );
    expect(measurement.executionSteps).toBeLessThanOrEqual(
      EMULATOR_PROTOCOL_PARAMETERS.maxTxExSteps,
    );
    const txHash = await signed.submit();
    await lucid.awaitTx(txHash);
    return txHash;
  };
  let split = lucid.newTx();
  for (let i = 0; i < 4; i++)
    split = split.pay.ToAddress(h.proverSigner.address, {
      lovelace: 10_000_000n,
    });
  const splitHash = await submit(
    "history-nonces",
    await split.complete({ localUPLCEval: true }),
  );
  const reserved = await lucid.utxosByOutRef(
    Array.from({ length: 4 }, (_, outputIndex) => ({
      txHash: splitHash,
      outputIndex,
    })),
  );
  reserved.sort((a, b) => a.outputIndex - b.outputIndex);
  expect(reserved).toHaveLength(4);
  const funding = async () =>
    (await lucid.wallet().getUtxos()).filter(
      (u) =>
        !reserved.some((n) => same(u, n)) &&
        u.scriptRef == null &&
        u.datum == null,
    );
  const recipes = (["Deposit", "Withdrawal"] as const).map(
    (kind, i): SDKUsers.EventHistoryRecipe => ({
      kind,
      hubPolicyId: h.contracts.hubOracle.policyId,
      initializationNonce: {
        transactionId: reserved[i]!.txHash,
        outputIndex: BigInt(reserved[i]!.outputIndex),
      },
      protectionDurationMs: 120_000n,
      ...bounds,
    }),
  );
  const applied = recipes.map((recipe) =>
    SDKUsers.applyEventHistoryValidators(
      SDK.parseFaultProofBlueprint(h.realBlueprint),
      "Custom",
      recipe,
    ),
  );

  const scripts: UTxO[] = [];
  for (const a of applied) {
    const txHash = await submit(
      "publish-history-list",
      await lucid
        .newTx()
        .collectFrom(await funding())
        .pay.ToAddressWithData(
          h.contracts.hubOracle.spendingScriptAddress,
          undefined,
          { lovelace: 100_000_000n },
          a.validator,
        )
        .complete({ coinSelection: false, localUPLCEval: true }),
    );
    scripts.push((await lucid.utxosByOutRef([{ txHash, outputIndex: 0 }]))[0]!);
  }
  let register = lucid
    .newTx()
    .collectFrom(await funding())
    .readFrom(scripts);
  for (const a of applied)
    register = register.register.Stake(a.rewardAddress, Data.void());
  await submit(
    "register-history-observers",
    await register.complete({ coinSelection: false, localUPLCEval: true }),
  );
  const inputs = [...(await funding()), reserved[0]!, reserved[1]!];
  const validTo = h.emulator.now() + 10_000;
  let init = lucid
    .newTx()
    .collectFrom(inputs)
    .readFrom(scripts)
    .validFrom(h.emulator.now())
    .validTo(validTo);
  for (let i = 0; i < 2; i++) {
    const a = applied[i]!;
    const root: SDKUsers.EventHistoryNode = {
      position: "Root",
      next: null,
      protected_until: BigInt(validTo - 1) + recipes[i]!.protectionDurationMs,
      payload: "RootContent",
    };
    init = init
      .withdraw(a.rewardAddress, 0n, (ctx) =>
        Data.to(
          {
            Initialize: {
              nonce_input_index: inputAt(ctx, reserved[i]!),
              root_output_index: BigInt(i),
            },
          },
          SDKUsers.EventHistoryObserve,
        ),
      )
      .mintAssets({ [a.policyId]: 1n }, Data.void())
      .pay.ToContract(
        a.address,
        { kind: "inline", value: Data.to(root, SDKUsers.EventHistoryNode) },
        { lovelace: 3_000_000n, [a.policyId]: 1n },
      );
  }
  await submit(
    "initialize-history-lists",
    await init.complete({ coinSelection: false, localUPLCEval: true }),
  );
  h.emulator.awaitSlot(130);
  const validator = (i: number): SDK.AuthenticatedValidator => {
    const a = applied[i]!;
    return {
      policyId: a.policyId,
      mintingScript: a.validator,
      mintingScriptCBOR: a.validator.script,
      spendingScript: a.validator,
      spendingScriptCBOR: a.validator.script,
      spendingScriptHash: a.policyId,
      spendingScriptAddress: a.address,
    };
  };
  const contracts = {
    ...h.contracts,
    deposit: validator(0),
    withdrawal: validator(1),
  };
  return {
    contracts,
    recipes,
    applied,
    scripts,
    submit,
    nonce: (kind: SDKUsers.EventHistoryKind) =>
      reserved[kind === "Deposit" ? 2 : 3]!,
    admit: async (
      hub: UTxO,
      payload: SDKUsers.EventHistoryPayload,
      header: SDK.Header,
      lockedAssets?: Assets,
    ) => {
      const i = "DepositPayload" in payload ? 0 : 1;
      const a = applied[i]!;
      const recipe = recipes[i]!;
      const validTo = Number(header.endTime) + 1 - SDK.EVENT_WAIT_DURATION_MS;
      const context = {
        lucid,
        applied: a,
        recipe,
        hubReference: hub,
        scriptReference: scripts[i]!,
        fundingInputs: await funding(),
      };
      const reclaimAuth: SDK.CredentialD = {
        PublicKeyCredential: [h.proverSigner.paymentKeyHash],
      };
      const plan = SDKUsers.prepareEventHistoryPayload(
        payload,
        reclaimAuth,
        recipe,
      );
      let externalData: UTxO | undefined;
      if (plan.kind === "External") {
        const publication = await SDKUsers.buildEventHistoryPublication(
          context,
          payload,
          reclaimAuth,
          Math.max(validTo, h.emulator.now() + 60_000),
        );
        const txHash = await submit(
          "prepublish-family-history",
          publication.tx,
        );
        externalData = (
          await lucid.utxosByOutRef([
            { txHash, outputIndex: publication.publicationOutputIndex },
          ])
        )[0]!;
      }
      const target = validTo - 10_000;
      if (h.emulator.now() < target)
        h.emulator.awaitSlot(Math.ceil((target - h.emulator.now()) / 1000));
      expect(h.emulator.now()).toBeLessThan(validTo);
      const admission = await SDKUsers.buildEventHistoryAdmission(
        { ...context, fundingInputs: await funding() },
        {
          payload,
          reclaimAuth,
          nonce: reserved[i + 2]!,
          assets: lockedAssets ?? {
            lovelace: i === 0 ? 25_000_000n : 10_000_000n,
          },
          structuralLovelace: i === 0 ? 5_000_000n : 0n,
          structuralRefundKey: h.proverSigner.paymentKeyHash,
          externalData,
          validFrom: h.emulator.now() - 60_000,
          validTo,
        },
      );
      await submit("admit-family-history", admission.tx);
      const id =
        "DepositPayload" in payload
          ? payload.DepositPayload.event.id
          : payload.WithdrawalPayload.event.id;
      const witness = await SDKUsers.fetchEventHistoryWitness(
        { utxosAt: (address) => lucid.utxosAt(address) },
        {
          policyId: a.policyId,
          address: a.address,
          retentionAddress: a.retention.address,
          inlineLimitBytes: recipe.inlineLimitBytes,
        },
        id,
      );
      expect(witness.kind).toBe("Present");
      if (witness.kind !== "Present")
        throw new Error("Admitted event is missing");
      const captured = SDKUsers.captureEventHistoryWitness(
        witness,
        a.policyId,
        recipe.kind,
      );
      return {
        witness,
        captured,
        openingCbor: Data.to(
          {
            RetainedEventData: {
              payload: captured.payload,
              original_assets: captured.originalAssets,
            },
          },
          SDKFraudProof.FabricatedDepositAuthenticContentOpening,
        ),
        raw: {
          network: "Custom" as const,
          history: { ...recipe, retentionAddress: a.retention.address },
          hubOraclePolicyId: recipe.hubPolicyId,
          hubOracleUtxo: hub,
          anchor: witness.anchor.utxo,
          ...(externalData ? { retainedDataUtxo: externalData } : {}),
        },
      };
    },
  };
};
