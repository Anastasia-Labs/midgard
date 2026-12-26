import { plutusConstrFieldCbor } from "@al-ft/midgard-core/plutus-data-cbor";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import * as SDKUsers from "@al-ft/midgard-sdk/users";
import { deriveCanonicalOriginalDepositTransitionEffect } from "@al-ft/midgard-validation/transition-effect";
import {
  credentialToAddress,
  Data,
  getAddressDetails,
  Lucid,
  type LucidEvolution,
  type Provider,
  toUnit,
  type TxSignBuilder,
  type UTxO,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";
import type { publishWorkflowDeployment } from "mg-sequencer/tests/helpers/published-workflow-deployment.publish-workflow-deployment";

import {
  buildPastProtectedPredecessor,
  ledgerClock,
} from "../support/history-predecessor-hold.js";
import type {
  MintDepositInput,
  MintedL1Deposit,
  MintedL1ForcedTxOrder,
  MintedL1Withdrawal,
  MintForcedTxOrderInput,
  MintWithdrawalInput,
} from "./adversarial-fuzz.types.js";

export type PublishedEmulatorDeployment = Awaited<
  ReturnType<typeof publishWorkflowDeployment>
>;

export const requireReference = (
  references: ReadonlyMap<string, UTxO>,
  name: string,
): UTxO => {
  const utxo = references.get(name);
  if (utxo === undefined) {
    throw new Error(`Missing published reference script: ${name}`);
  }
  return utxo;
};

export const makeEmulatorLucid = async (
  deployment: PublishedEmulatorDeployment,
  provider: Provider,
): Promise<LucidEvolution> =>
  await Lucid(
    provider,
    deployment.manifest.network,
    deployment.manifest.network === "Custom"
      ? { slotConfig: deployment.manifest.l1SlotConfig }
      : {},
  );

export const signSubmitAndAwait = async (
  lucid: LucidEvolution,
  unsigned: TxSignBuilder,
): Promise<string> => {
  const signed = await unsigned.sign.withWallet().complete();
  const txHash = await signed.submit();
  await lucid.awaitTx(txHash, 500);
  return txHash;
};

export const stateQueueNodeUtxos = (
  deployment: PublishedEmulatorDeployment,
  headerHash: string,
): Promise<UTxO[]> =>
  deployment.emulator.getUtxosWithUnit(
    deployment.contracts.stateQueue.spendingScriptAddress,
    toUnit(
      deployment.contracts.stateQueue.policyId,
      SDK.STATE_QUEUE_NODE_ASSET_NAME_PREFIX + headerHash,
    ),
  );

const selectPlainNonceUtxo = (utxos: readonly UTxO[]): UTxO => {
  const plain = utxos
    .filter(
      (utxo) =>
        utxo.datum == null &&
        utxo.datumHash == null &&
        utxo.scriptRef == null &&
        Object.keys(utxo.assets).every((unit) => unit === "lovelace"),
    )
    .sort((left, right) =>
      left.assets.lovelace > right.assets.lovelace
        ? -1
        : left.assets.lovelace < right.assets.lovelace
          ? 1
          : 0,
    );
  const chosen = plain[0];
  if (chosen === undefined) {
    throw new Error("Operator wallet has no plain ADA UTxO for nonce");
  }
  return chosen;
};

export const createL1EventMinters = ({
  deployment,
  txOrderMintRefUtxo,
  forcedPublisherLucid,
}: Readonly<{
  readonly deployment: PublishedEmulatorDeployment;
  readonly txOrderMintRefUtxo: UTxO;
  readonly forcedPublisherLucid?: LucidEvolution;
}>) => {
  const { contracts, chain, references, operatorLucid } = deployment;
  const histories = SDKUsers.requireEventHistoryContracts(contracts);
  const depositHistory = SDKUsers.eventHistoryDeploymentFromContracts(
    histories.deposit,
  );
  const withdrawalHistory = SDKUsers.eventHistoryDeploymentFromContracts(
    histories.withdrawal,
  );

  const mintDeposit = async (
    input: MintDepositInput,
  ): Promise<MintedL1Deposit> => {
    const built = await buildPastProtectedPredecessor(
      () =>
        Effect.runPromise(
          SDKUsers.buildUnsignedDepositTxWithMetadataProgram(
            operatorLucid,
            contracts,
            {
              l2Address: input.l2Address,
              l2Datum: input.l2Datum ?? null,
              lovelace: input.lovelace,
              additionalAssets: input.additionalAssets ?? {},
              referenceScripts: {
                depositMinting: requireReference(references, "depositMint"),
              },
            },
          ),
        ),
      ledgerClock(chain),
    );
    await signSubmitAndAwait(operatorLucid, built.tx);
    const orders = await Effect.runPromise(
      SDKUsers.fetchDepositUTxOsProgram(operatorLucid, depositHistory),
    );
    const order = orders.find(
      (candidate) => candidate.assetName === built.metadata.depositAssetName,
    );
    if (order === undefined) {
      throw new Error(
        `Minted deposit ${built.metadata.depositAssetName} absent from authenticated history`,
      );
    }
    const effect = deriveCanonicalOriginalDepositTransitionEffect({
      configuredNetwork: deployment.manifest.network,
      eventId: order.event.id,
      l2Address: order.event.info.l2_address,
      l2NetworkId: order.event.info.l2_network_id,
      l2DatumCbor:
        order.event.info.l2_datum === null
          ? null
          : Buffer.from(
              plutusConstrFieldCbor(order.infoCbor.toString("hex"), [2, 0]),
              "hex",
            ),
      originalAssets: order.originalAssets,
    });
    const op = effect.operations[0];
    if (op?.type !== "insert") {
      throw new Error("Minted deposit produced no canonical insertion effect");
    }
    return {
      order,
      inclusionTimeMs: Number(order.facts.inclusion_time),
      outRefCbor: op.outRefCbor,
      outputCbor: op.outputCbor,
    };
  };

  const mintWithdrawal = async (
    input: MintWithdrawalInput,
  ): Promise<MintedL1Withdrawal> => {
    const ownerPub = input.l2OwnerKey.to_public();
    const ownerHash = ownerPub.hash();
    const l2Owner = ownerHash.to_hex();
    ownerHash.free();
    ownerPub.free();
    const l2ValueMap = new Map<string, Map<string, bigint>>([
      ["", new Map([["", input.l2Value]])],
    ]);
    if (input.additionalAssets !== undefined) {
      for (const [policyId, assets] of input.additionalAssets) {
        l2ValueMap.set(policyId, new Map(assets));
      }
    }
    const body: SDK.WithdrawalBody = {
      l2_outref: input.l2OutRef,
      l2_owner: l2Owner,
      l2_value: l2ValueMap,
      l1_address: input.l1Address,
      l1_datum: "NoDatum",
    };
    const validSignature = SDK.signWithdrawalBody(input.l2OwnerKey, body);
    const signature: SDK.WithdrawalSignature = input.corruptSignature
      ? [
          validSignature[0],
          `${validSignature[1].slice(0, -2)}${validSignature[1].endsWith("00") ? "01" : "00"}`,
        ]
      : validSignature;
    const built = await buildPastProtectedPredecessor(
      () =>
        Effect.runPromise(
          SDKUsers.buildUnsignedWithdrawalTxWithMetadataProgram(
            operatorLucid,
            contracts,
            {
              body,
              signature,
              refundAddress: input.l1Address,
              refundDatum: "NoDatum",
              referenceScripts: {
                withdrawalMinting: requireReference(
                  references,
                  "withdrawalMint",
                ),
              },
            },
          ),
        ),
      ledgerClock(chain),
    );
    await signSubmitAndAwait(operatorLucid, built.tx);
    const orders = await Effect.runPromise(
      SDKUsers.fetchWithdrawalUTxOsProgram(operatorLucid, withdrawalHistory),
    );
    const order = orders.find(
      (candidate) =>
        contracts.withdrawal.policyId + candidate.assetName ===
        built.metadata.withdrawalAuthUnit,
    );
    if (order === undefined) {
      throw new Error(
        `Minted withdrawal ${built.metadata.withdrawalAuthUnit} absent from authenticated history`,
      );
    }
    return {
      order,
      inclusionTimeMs: Number(order.facts.inclusion_time),
    };
  };

  const mintForcedTxOrder = async (
    input: MintForcedTxOrderInput,
  ): Promise<MintedL1ForcedTxOrder> => {
    const operatorAddress = await operatorLucid.wallet().address();
    const operatorPaymentCredential =
      getAddressDetails(operatorAddress).paymentCredential!;
    const enterprisePublisherAddress = credentialToAddress(
      deployment.manifest.network,
      operatorPaymentCredential,
    );
    const owner = Buffer.from(operatorPaymentCredential.hash, "hex");
    const material = SDKUsers.deriveTxOrderMaterial({
      submittedTxCbor: input.submittedTxCbor,
      owner,
    });
    const plan = SDKUsers.planTxOrderMaterialCarriage({ material, owner });
    const carriageReferenceInputs: UTxO[] = [];
    const certMintRef = requireReference(
      references,
      "fieldPreimageCertificateMint",
    );
    for (const field of plan.referenced) {
      const chunkUtxos: UTxO[] = [];
      for (const publication of SDKStateQueue.fieldPreimagePublicationOutputs(
        field.plan,
      )) {
        const pubLucid = forcedPublisherLucid ?? operatorLucid;
        const pubTx = await Effect.runPromise(
          SDKStateQueue.buildUnsignedFieldPreimagePublicationProgram(pubLucid, {
            publication,
            publisherAddress: enterprisePublisherAddress,
          }),
        );
        const pubHash = await signSubmitAndAwait(pubLucid, pubTx);
        const [utxo] = await pubLucid.utxosByOutRef([
          { txHash: pubHash, outputIndex: 0 },
        ]);
        if (utxo === undefined) {
          throw new Error("Forced order carriage publication output missing");
        }
        carriageReferenceInputs.push(utxo);
        chunkUtxos.push(utxo);
      }
      if (field.plan.tier === "Certified") {
        const certTx = await Effect.runPromise(
          SDKStateQueue.buildUnsignedFieldPreimageCertificationProgram(
            operatorLucid,
            {
              sourceKind: 1n,
              plan: field.plan,
              certificatePolicyId: contracts.fieldPreimageCertificate.policyId,
              certificateAddress:
                contracts.fieldPreimageCertificate.spendingScriptAddress,
              certificatePolicyReferenceUtxo: certMintRef,
              chunkUtxos,
              compactCbor: material.submitted_source.compact_cbor,
              witnessSetCompactCbor:
                material.submitted_source.witness_set_compact_cbor,
            },
          ),
        );
        const certHash = await signSubmitAndAwait(operatorLucid, certTx);
        const [utxo] = await operatorLucid.utxosByOutRef([
          { txHash: certHash, outputIndex: 0 },
        ]);
        if (utxo === undefined) {
          throw new Error("Forced order field certificate output missing");
        }
        carriageReferenceInputs.push(utxo);
      }
    }
    const nonceInput = selectPlainNonceUtxo(
      await operatorLucid.wallet().getUtxos(),
    );
    const refundAddress = await Effect.runPromise(
      SDK.addressDataFromBech32(operatorAddress),
    );
    const built = await Effect.runPromise(
      SDKUsers.buildUnsignedTxOrderTxWithMetadataProgram(
        operatorLucid,
        contracts,
        {
          nonceInput,
          submittedTxCbor: input.submittedTxCbor.toString("hex"),
          carriageReferenceInputs,
          fieldPreimageCertificatePolicyId:
            contracts.fieldPreimageCertificate.policyId,
          refundAddress,
          lovelace: input.lovelace ?? 3_000_000n,
          referenceScripts: { txOrderMinting: txOrderMintRefUtxo },
        },
      ),
    );
    await signSubmitAndAwait(operatorLucid, built.tx);
    const [utxo] = await operatorLucid.utxosAtWithUnit(
      contracts.txOrder.spendingScriptAddress,
      built.metadata.txOrderAuthUnit,
    );
    if (utxo === undefined || utxo.datum == null) {
      throw new Error(
        `Minted forced tx order ${built.metadata.txOrderAuthUnit} missing on-chain`,
      );
    }
    return {
      utxo,
      txOrderId: built.metadata.txOrderId,
      datum: Data.from(utxo.datum, SDKUsers.TxOrderDatum),
      inclusionTimeMs: built.metadata.inclusionTime,
    };
  };

  return { mintDeposit, mintWithdrawal, mintForcedTxOrder };
};
