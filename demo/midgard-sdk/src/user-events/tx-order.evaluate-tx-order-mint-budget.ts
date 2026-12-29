import {
  computeHash32,
  PLUTUS_V3_CANONICAL_COST_MODEL_VIEW,
  SCRIPT_BUDGET_BASIS,
} from "@al-ft/midgard-core";
import { readCborBytes } from "@al-ft/midgard-core/codec/cbor";
import { MidgardForcedTxOrderMintCapacityExceeded } from "@al-ft/midgard-core/consensus-validation";
import { SELECTED_DEPLOYMENT_PROFILE } from "@al-ft/midgard-core/deployment-profile";
import {
  Constr,
  credentialToAddress,
  Data,
  fromHex,
  toUnit,
  type UTxO,
} from "@lucid-evolution/lucid";
import { eval_program_raw } from "@lucid-evolution/uplc";
import { Effect } from "effect";

import {
  AddressData,
  addressDataFromBech32,
  outputReferenceFromUTxO,
} from "../common.js";
import {
  deriveFieldPreimageCertification,
  fieldPreimagePublicationOutputs,
} from "../fraud-proof/field-preimage-carriage.js";
import { HUB_ORACLE_ASSET_NAME, HubOracleDatum } from "../hub-oracle.js";
import {
  EVENT_WAIT_DURATION_MS,
  MAX_EVENT_VALIDITY_RANGE_LENGTH_MS,
} from "../protocol-parameters.js";
import {
  encodeUserEventWitnessMintOrBurnRedeemer,
  outputReferenceToPlutusDataCbor,
  userEventWitnessScriptHash,
} from "./internals.js";
import type { TxOrderCarriagePlan } from "./tx-order.derive-tx-order-material.js";
import {
  type SubmitTxOrderConfig,
  TxOrderDatum,
  txOrderDatumForMint,
  type TxOrderMaterial,
} from "./tx-order.submit-tx-order-config.js";
import { encodeTxOrderMintRedeemer } from "./tx-order.tx-order-material-carriage-vector.js";

export type TxOrderMintBudgetInput = {
  readonly txOrderMintingScriptCBOR: string;
  readonly txOrderPolicyId: string;
  readonly txOrderAddress: string;
  readonly hubOraclePolicyId: string;
  readonly fieldPreimageCertificatePolicyId?: string;
  readonly material: TxOrderMaterial;
  readonly plan: TxOrderCarriagePlan;
  readonly budgetBasis?: typeof SCRIPT_BUDGET_BASIS;
} & Partial<Pick<SubmitTxOrderConfig, "refundAddress" | "refundDatum">>;

const flatProgram = (cbor: string): Uint8Array => {
  let bytes: Uint8Array = fromHex(cbor);
  while (bytes[0]! >> 5 === 2) {
    const { value, nextOffset } = readCborBytes(bytes, 0, "tx-order mint");
    if (nextOffset !== bytes.length)
      throw new Error("Trailing bytes after tx-order mint script");
    bytes = value;
  }
  return bytes;
};

const none = new Constr<Data>(1, []);
const nonce = { txHash: "01".repeat(32), outputIndex: 0 };
const key = "03".repeat(28);
const wallet: AddressData = {
  paymentCredential: { PublicKeyCredential: [key] },
  stakeCredential: null,
};
const bound = (time: bigint) =>
  new Constr<Data>(0, [new Constr(1, [time]), new Constr(1, [])]);
const start = 1_000n;
const end = start + MAX_EVENT_VALIDITY_RANGE_LENGTH_MS;

const output = (address: AddressData, datum?: Data, unit?: string) => {
  const value = new Map([["", new Map([["", 3_000_000n]])]]);
  if (unit !== undefined)
    value.set(unit.slice(0, 56), new Map([[unit.slice(56), 1n]]));
  return new Constr<Data>(0, [
    Data.castTo(address, AddressData),
    value,
    datum === undefined ? new Constr(0, []) : new Constr(2, [datum]),
    none,
  ]);
};

const mintContext = (input: TxOrderMintBudgetInput): Data => {
  const {
    txOrderPolicyId: policy,
    hubOraclePolicyId: hub,
    plan,
    fieldPreimageCertificatePolicyId: certificatePolicyId,
  } = input;
  const address = Effect.runSync(addressDataFromBech32(input.txOrderAddress));
  const hubAddress: AddressData = {
    paymentCredential: { ScriptCredential: [hub] },
    stakeCredential: null,
  };
  // Only the order contract is looked up. Fill the other deployment slots
  // with valid script credentials, keeping the hub schema authoritative.
  const hubDatum = Data.to(
    {
      registered_operators: hub,
      active_operators: hub,
      retired_operators: hub,
      scheduler: hub,
      state_queue: hub,
      fraud_proof_catalogue: hub,
      fraud_proof: hub,
      deposit: hub,
      withdrawal: hub,
      tx_order: policy,
      registered_operators_addr: hubAddress,
      active_operators_addr: hubAddress,
      retired_operators_addr: hubAddress,
      scheduler_addr: hubAddress,
      state_queue_addr: hubAddress,
      fraud_proof_catalogue_addr: hubAddress,
      fraud_proof_addr: hubAddress,
      deposit_addr: hubAddress,
      withdrawal_addr: hubAddress,
      tx_order_addr: address,
      reserve_addr: hubAddress,
      reserve_observer: hub,
      fee_accounts: hub,
      fee_accounts_addr: hubAddress,
    },
    HubOracleDatum,
  );

  // One synthetic transaction with increasing output indices keeps the
  // reference order identical in the ledger view and the builder's resolver.
  const referenceInputs: UTxO[] = [];
  const reference = (datum: string, script?: string, unit?: string) => {
    const ref = {
      txHash: "02".repeat(32),
      outputIndex: referenceInputs.length,
    };
    referenceInputs.push({
      ...ref,
      datum,
      address: credentialToAddress(
        SELECTED_DEPLOYMENT_PROFILE.network,
        script === undefined
          ? { type: "Key", hash: key }
          : { type: "Script", hash: script },
      ),
      assets: {
        lovelace: 3_000_000n,
        ...(unit === undefined ? {} : { [unit]: 1n }),
      },
    });
  };
  reference(hubDatum, hub, toUnit(hub, HUB_ORACLE_ASSET_NAME));
  for (const field of plan.referenced) {
    for (const publication of fieldPreimagePublicationOutputs(field.plan))
      reference(publication.datumCbor);
    if (field.plan.tier === "Certified") {
      if (certificatePolicyId === undefined)
        throw new Error(
          `Certified carriage for ${field.fieldName} requires fieldPreimageCertificatePolicyId`,
        );
      const certificate = deriveFieldPreimageCertification(field.plan);
      reference(
        certificate.datumCbor,
        certificatePolicyId,
        toUnit(certificatePolicyId, certificate.assetNameHex),
      );
    }
  }

  const nonceCbor = outputReferenceToPlutusDataCbor(nonce);
  const nonceName = computeHash32(fromHex(nonceCbor)).toString("hex");
  const witness = userEventWitnessScriptHash(nonceName);
  const datum = txOrderDatumForMint(
    input.material,
    outputReferenceFromUTxO(nonce),
    end + BigInt(EVENT_WAIT_DURATION_MS),
    witness,
    {
      refundAddress: input.refundAddress ?? wallet,
      refundDatum: input.refundDatum,
    },
  );
  // Minting precedes Certifying in ledger redeemer order.
  const minting = new Constr<Data>(0, [policy]);
  const redeemer = Data.from(
    encodeTxOrderMintRedeemer(
      {
        nonceInputIndex: 0n,
        eventOutputIndex: 0n,
        hubRefInputIndex: 0n,
        witnessRegistrationRedeemerIndex: 1n,
      },
      { plan, certificatePolicyId, referenceInputs },
    ),
  );
  const cert = new Constr<Data>(0, [new Constr(1, [witness]), none]);
  const redeemers = new Map<Data, Data>([
    [minting, redeemer],
    [
      new Constr(3, [0n, cert]),
      Data.from(encodeUserEventWitnessMintOrBurnRedeemer(policy)),
    ],
  ]);
  const txInfo = new Constr<Data>(0, [
    [new Constr(0, [Data.from(nonceCbor), output(wallet)])],
    referenceInputs.map(
      (ref) =>
        new Constr<Data>(0, [
          Data.from(outputReferenceToPlutusDataCbor(ref)),
          output(
            Effect.runSync(addressDataFromBech32(ref.address)),
            Data.from(ref.datum!),
            Object.keys(ref.assets).find((unit) => unit !== "lovelace"),
          ),
        ]),
    ),
    [
      output(
        address,
        Data.castTo(datum, TxOrderDatum),
        toUnit(policy, nonceName),
      ),
    ],
    0n,
    new Map([[policy, new Map([[nonceName, 1n]])]]),
    [cert],
    new Map(),
    new Constr(0, [bound(start), bound(end)]),
    [],
    redeemers,
    new Map(),
    "00".repeat(32),
    new Map(),
    [],
    none,
    none,
  ]);
  return new Constr<Data>(0, [txInfo, redeemer, minting]);
};

/**
 * Exact cost of the applied mint for a minimal V3 context with this carriage.
 * Additional inputs, final indices and other scripts still require local
 * evaluation of the completed transaction. The evaluation cap is separate
 * from the admission basis so oversized orders can report their full cost.
 */
export const evaluateTxOrderMintBudget = (
  input: Omit<TxOrderMintBudgetInput, "budgetBasis">,
) => {
  const result = eval_program_raw(
    flatProgram(input.txOrderMintingScriptCBOR),
    [fromHex(Data.to(mintContext(input)))],
    3,
    11,
    BigInt64Array.from(PLUTUS_V3_CANONICAL_COST_MODEL_VIEW.map(BigInt)),
    200_000_000_000n,
    500_000_000n,
    false,
  );
  try {
    if (!result.ok)
      throw new Error(
        `tx_order_v1.mint evaluation failed (UPLC error kind ${result.error_kind})`,
      );
    return { mem: Number(result.mem), cpu: Number(result.cpu) };
  } finally {
    result.free?.();
  }
};

/**
 * Evaluates the applied mint and throws {@link MidgardForcedTxOrderMintCapacityExceeded}
 * if either memory or CPU exceeds the execution basis.
 */
export const assertTxOrderFitsMintBudget = (input: TxOrderMintBudgetInput) => {
  const basis = input.budgetBasis ?? SCRIPT_BUDGET_BASIS;
  const cost = evaluateTxOrderMintBudget(input);
  if (cost.mem > basis.mem || cost.cpu > basis.cpu) {
    throw new MidgardForcedTxOrderMintCapacityExceeded(
      { mem: BigInt(cost.mem), cpu: BigInt(cost.cpu) },
      basis,
    );
  }
  return cost;
};
