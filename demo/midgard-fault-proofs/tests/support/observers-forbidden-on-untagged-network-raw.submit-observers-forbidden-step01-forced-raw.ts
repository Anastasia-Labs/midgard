import {
  encodeMidgardFieldPreimage,
  materializeMidgardNativeTxFromCanonical,
  type MidgardNativeTxFull,
} from "@al-ft/midgard-core";
import {
  forcedLeafMembershipV1,
  type ForcedTransactionSourceMembershipProof,
  requireInputIndex,
  requireOwnSpendPurpose,
  requireUniqueOutputIndex,
} from "@al-ft/midgard-sdk/core";
import {
  type BuildTxWithRedeemer,
  Data,
  type LucidEvolution,
  type UTxO,
} from "@lucid-evolution/lucid";

import {
  requireLinearFaultReferenceScript,
  requireLinearFaultThreadUtxo,
} from "../../src/linear-fault-family.js";
import { buildLinearFaultContinue } from "../../src/linear-fault-submit.js";
import type { ObserversForbiddenContracts } from "../../src/observers-forbidden-on-untagged-network/contracts.js";
import {
  classifyObserversForbiddenFinding,
  type ObserversForbiddenFinding,
} from "../../src/observers-forbidden-on-untagged-network/family.js";
import {
  ObserversForbiddenStep01RedeemerSchema,
  ObserversForbiddenStep02DatumSchema,
} from "../../src/observers-forbidden-on-untagged-network/schemas.js";
import type { ResolvedProverSigner } from "../../src/runtime.js";
import { requireInitialStepDatum } from "../../src/step-support.js";
import { computationThreadOutputPredicate } from "../../src/tx-layout.js";
import { makeNativeTx } from "./emulator/native-tx.js";
import { buildAndSubmitTransaction } from "./submit-steps.js";

export const FAMILY = "observers-forbidden-on-untagged-network";

/** Deterministic 28-byte observer hashes, strictly ascending by first byte. */
export const observerHashes = (count: number): Buffer[] =>
  Array.from({ length: count }, (_, index) => Buffer.alloc(28, index + 1));

export type ObserverShape = Readonly<{
  label: string;
  observerCount: number;
  networkId: 0 | 1 | 255;
  /** 32 bytes of lowercase hex; the zero hash is the canonical absent value. */
  scriptIntegrityHash: string;
  fee: bigint;
  nativeTx: MidgardNativeTxFull;
  fieldPreimage: Uint8Array;
}>;

export const observerShape = ({
  label,
  observerCount,
  networkId,
  scriptIntegrityHash,
  fee = 7n,
}: {
  readonly label: string;
  readonly observerCount: number;
  readonly networkId: 0 | 1 | 255;
  readonly scriptIntegrityHash: string;
  readonly fee?: bigint;
}): ObserverShape => {
  const fieldPreimage = encodeMidgardFieldPreimage(
    observerHashes(observerCount),
  );
  const base = makeNativeTx({ spendInputCbors: [], fee });
  const nativeTx = materializeMidgardNativeTxFromCanonical({
    version: base.version,
    validity: base.validity,
    body: {
      ...base.body,
      requiredObserversPreimageCbor: fieldPreimage,
      networkId: BigInt(networkId),
      scriptIntegrityHash: Buffer.from(scriptIntegrityHash, "hex"),
    },
    witnessSet: base.witnessSet,
  });
  return Object.freeze({
    label,
    observerCount,
    networkId,
    scriptIntegrityHash,
    fee,
    nativeTx,
    fieldPreimage,
  });
};

/**
 * Forced step 01 with the successor exposed: `nextStepIndex` names a step
 * other than the one the validator was applied with, so the deterministic
 * successor check refuses the continuation on chain.
 */
export const submitObserversForbiddenStep01ForcedRaw = async ({
  lucid,
  contracts,
  categoryId,
  signer,
  threadOutRef,
  finding,
  forcedSource,
  referenceScriptUtxo,
  nextStepIndex = 1,
}: {
  readonly lucid: LucidEvolution;
  readonly contracts: ObserversForbiddenContracts;
  readonly categoryId: string;
  readonly signer: ResolvedProverSigner;
  readonly threadOutRef: string;
  readonly finding: ObserversForbiddenFinding;
  readonly forcedSource: Readonly<Record<string, unknown>>;
  readonly referenceScriptUtxo: UTxO;
  readonly nextStepIndex?: 0 | 1;
}) => {
  const exact = classifyObserversForbiddenFinding(finding);
  const { threadUtxo, threadToken } = await requireLinearFaultThreadUtxo({
    lucid,
    contracts,
    categoryId,
    family: FAMILY,
    stepIndex: 0,
    threadOutRef,
  });
  requireInitialStepDatum({ threadUtxo, signer });
  signer.selectWallet(lucid);
  const stepReference = requireLinearFaultReferenceScript({
    utxo: referenceScriptUtxo,
    expectedScriptHash: contracts.steps[0].spendingScriptHash,
    family: FAMILY,
    stepIndex: 0,
  });
  const datum = Data.to(
    {
      fraud_prover: signer.paymentKeyHash,
      data: { subject: exact.subject, network_id: BigInt(exact.networkId) },
    } as never,
    ObserversForbiddenStep02DatumSchema as never,
  );
  const nextStep = contracts.steps[nextStepIndex];
  const outputMatches = computationThreadOutputPredicate({
    address: nextStep.spendingScriptAddress,
    datum,
    unit: threadToken.unit,
  });
  const redeemer = ((ctx) => {
    requireOwnSpendPurpose(ctx, threadUtxo, `${FAMILY} raw forced step-01`);
    const outputIndex = requireUniqueOutputIndex(
      ctx.outputs,
      outputMatches,
      `${FAMILY} raw forced output`,
    );
    return Data.to(
      {
        Continue: [
          {
            source: {
              ForcedSource: {
                ...forcedSource,
                membership: forcedLeafMembershipV1(
                  forcedSource.membership as ForcedTransactionSourceMembershipProof,
                ),
                input_index: requireInputIndex(ctx, threadUtxo, FAMILY),
                output_index: outputIndex,
              },
            },
          },
        ],
      } as never,
      ObserversForbiddenStep01RedeemerSchema as never,
    );
  }) satisfies BuildTxWithRedeemer;
  return await buildAndSubmitTransaction(buildLinearFaultContinue, {
    lucid,
    signer,
    threadUtxo,
    threadUnit: threadToken.unit,
    stepReference,
    stepScript: contracts.steps[0].spendingScript,
    stepRole: `${FAMILY} raw forced step-01`,
    nextAddress: nextStep.spendingScriptAddress,
    nextDatum: datum,
    redeemer,
    awaitConfirmation: true,
  });
};
