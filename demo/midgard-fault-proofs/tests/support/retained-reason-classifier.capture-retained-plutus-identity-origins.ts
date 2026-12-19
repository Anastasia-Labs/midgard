import {
  computeMidgardForcedTxProofCommitment,
  decodeMidgardNativeTxFullFromCanonicalCbor,
  deriveMidgardForcedTxProofSource,
} from "@al-ft/midgard-core";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKUsers from "@al-ft/midgard-sdk/users";
import {
  CML,
  credentialToAddress,
  Data,
  scriptHashToCredential,
} from "@lucid-evolution/lucid";

import { captureTransitionTraceL1Events } from "../../src/transition-trace/l1-events.js";
import {
  computeFraudProofRawL1PointId,
  computeFraudProofRawL1RollbackCursor,
} from "../../src/workflow/raw-l1-snapshot.admit-fraud-proof-raw-l1-transaction.js";
import {
  FRAUD_PROOF_RAW_L1_SNAPSHOT_AUTHORITY,
  FRAUD_PROOF_RAW_L1_SNAPSHOT_SCHEMA_VERSION,
  type FraudProofRawL1Snapshot,
  type FraudProofRawL1SnapshotAuthority,
} from "../../src/workflow/raw-l1-snapshot.compute-fraud-proof-raw-l1-snapshot-evidence-digest.js";
import {
  computeFraudProofReleaseFinalityPolicyDigest,
  FRAUD_PROOF_RELEASE_FINALITY_POLICY_SCHEMA_VERSION,
  RELEASE_L1_FINALITY_POLICY,
} from "../../src/workflow/release-finality-policy.js";
import { inlineHistoryOrder } from "../helpers/history-witness-fixture.js";
import { TRANSITION_HISTORY_FIXTURE_PARAMETERS } from "../helpers/transition-history-fixture.js";
import { buildRetainedPlutusIdentityFixture } from "./retained-reason-classifier.build-retained-plutus-fixture.js";

/** Unit-only raw transaction fixture, admitted through the real snapshot owner. */
export const captureRetainedPlutusIdentityOrigins = async (
  fixture: Pick<
    Awaited<ReturnType<typeof buildRetainedPlutusIdentityFixture>>,
    "transaction" | "orderKey"
  > & {
    readonly historyOrders?: readonly {
      readonly payload: SDKUsers.EventHistoryPayload;
      readonly lovelace: bigint;
    }[];
    readonly block: Pick<
      Awaited<ReturnType<typeof buildRetainedPlutusIdentityFixture>>["block"],
      "header" | "headerHash" | "payloadEnvelopeCbor"
    >;
  },
  options: Readonly<{
    hubPolicy?: string;
    omitEvent?: boolean;
    inclusionTime?: bigint;
  }> = {},
) => {
  const hubPolicy = options.hubPolicy ?? "61".repeat(28);
  const depositPolicy = "62".repeat(28);
  const withdrawalPolicy = "63".repeat(28);
  const orderPolicy = "64".repeat(28);
  const dummy = "65".repeat(28);
  const addressData = (hash: string) => ({
    paymentCredential: { ScriptCredential: [hash] as [string] },
    stakeCredential: null,
  });
  const address = (hash: string) =>
    credentialToAddress("Preprod", scriptHashToCredential(hash));
  const hub: SDK.HubOracleDatum = {
    registered_operators: dummy,
    active_operators: dummy,
    retired_operators: dummy,
    scheduler: dummy,
    state_queue: dummy,
    fraud_proof_catalogue: dummy,
    fraud_proof: dummy,
    deposit: depositPolicy,
    withdrawal: withdrawalPolicy,
    tx_order: orderPolicy,
    registered_operators_addr: addressData(dummy),
    active_operators_addr: addressData(dummy),
    retired_operators_addr: addressData(dummy),
    scheduler_addr: addressData(dummy),
    state_queue_addr: addressData(dummy),
    fraud_proof_catalogue_addr: addressData(dummy),
    fraud_proof_addr: addressData(dummy),
    deposit_addr: addressData(depositPolicy),
    withdrawal_addr: addressData(withdrawalPolicy),
    tx_order_addr: addressData(orderPolicy),
    reserve_addr: addressData(dummy),
    reserve_observer: dummy,
    fee_accounts: dummy,
    fee_accounts_addr: addressData(dummy),
  };
  const submitted = deriveMidgardForcedTxProofSource(
    decodeMidgardNativeTxFullFromCanonicalCbor(
      fixture.transaction.canonicalCbor,
    ),
  );
  const order: SDKUsers.TxOrderDatum = {
    event: {
      id: fixture.orderKey,
      tx: {
        tx_id: fixture.transaction.txId,
        transaction_commitment:
          computeMidgardForcedTxProofCommitment(submitted).toString("hex"),
        submitted_source: {
          compact_cbor: submitted.compactCbor.toString("hex"),
          witness_set_compact_cbor:
            submitted.witnessSetCompactCbor.toString("hex"),
          field_preimage_lengths_cbor:
            submitted.fieldPreimageLengthsCbor.toString("hex"),
        },
      },
    },
    inclusion_time: options.inclusionTime ?? 1_749_999_999_000n,
    witness: dummy,
    refund_address: addressData(dummy),
    refund_datum: "NoDatum",
  };
  const hubUnit = hubPolicy + SDK.HUB_ORACLE_ASSET_NAME;
  const orderUnit = orderPolicy + "01";
  const entries = [
    {
      address: address(hubPolicy),
      unit: hubUnit,
      datumCbor: Data.to(hub, SDK.HubOracleDatum),
      lovelace: 3_000_000n,
    },
    ...(options.omitEvent
      ? []
      : [
          {
            address: address(orderPolicy),
            unit: orderUnit,
            datumCbor: Data.to(order, SDKUsers.TxOrderDatum),
            lovelace: 3_000_000n,
          },
        ]),
  ];
  for (const { payload, lovelace } of fixture.historyOrders ?? []) {
    const policy =
      "DepositPayload" in payload ? depositPolicy : withdrawalPolicy;
    const { key, datum, facts } = await inlineHistoryOrder(
      payload,
      order.inclusion_time,
    );
    entries.push({
      address: address(policy),
      unit: policy + key,
      datumCbor: datum,
      lovelace: lovelace + facts.structural_lovelace,
    });
  }
  const outputs = CML.TransactionOutputList.new();
  const mint = CML.Mint.new();
  for (const entry of entries) {
    const assets = CML.MultiAsset.new();
    const policy = CML.ScriptHash.from_hex(entry.unit.slice(0, 56));
    const name = CML.AssetName.from_hex(entry.unit.slice(56));
    assets.set(policy, name, 1n);
    mint.set(policy, name, 1n);
    const output = CML.TransactionOutput.new(
      CML.Address.from_bech32(entry.address),
      CML.Value.new(entry.lovelace, assets),
      CML.DatumOption.new_datum(CML.PlutusData.from_cbor_hex(entry.datumCbor)),
    );
    outputs.add(output);
  }
  const inputs = CML.TransactionInputList.new();
  inputs.add(
    CML.TransactionInput.new(CML.TransactionHash.from_hex("31".repeat(32)), 0n),
  );
  const body = CML.TransactionBody.new(inputs, outputs, 170_000n);
  body.set_mint(mint);
  const txHash = CML.hash_transaction(body).to_hex();
  const spent = CML.TransactionOutput.new(
    CML.Address.from_bech32(address(dummy)),
    CML.Value.from_coin(
      fixture.historyOrders
        ? entries.reduce((coin, entry) => coin + entry.lovelace, body.fee())
        : 10_000_000n,
    ),
  ).to_canonical_cbor_hex();
  const point = (slot: string, blockNo: string, byte: string) => {
    const value = { slot, blockNo, blockHash: byte.repeat(32) };
    return { ...value, pointId: computeFraudProofRawL1PointId(value) };
  };
  const included = point("1070", "70", "41");
  const cursor = point("1071", "71", "42");
  const tip = point("1100", "100", "43");
  const policy = { ...RELEASE_L1_FINALITY_POLICY };
  const finality = {
    schemaVersion: FRAUD_PROOF_RELEASE_FINALITY_POLICY_SCHEMA_VERSION,
    hubOraclePolicyId: "d1".repeat(28),
    blueprintHash: "e1".repeat(32),
    policyDigest: computeFraudProofReleaseFinalityPolicyDigest(policy),
    policy,
  };
  const authority: FraudProofRawL1SnapshotAuthority = {
    authorityVersion: FRAUD_PROOF_RAW_L1_SNAPSHOT_AUTHORITY,
    capture: async (request) => ({
      snapshot: {
        schemaVersion: FRAUD_PROOF_RAW_L1_SNAPSHOT_SCHEMA_VERSION,
        hubOraclePolicyId: request.hubOraclePolicyId,
        blueprintHash: request.blueprintHash,
        finalityPolicyDigest: request.finalityPolicyDigest,
        headerHash: request.headerHash,
        provenance: {
          trustClass: "authenticated_cardano_l1",
          sourceId: "retained-origin-unit-fixture",
          grade: "security",
          sourceMode: "local_chain_follower",
          boundaryPoint: cursor,
          tipPoint: tip,
        },
        cursor: {
          point: cursor,
          tip,
          confirmationDepth: 30,
          rollbackCursor: computeFraudProofRawL1RollbackCursor({
            ...request,
            sourceId: "retained-origin-unit-fixture",
            pointId: cursor.pointId,
          }),
        },
        scopes: request.scopes.map((scope) => ({
          ...scope,
          utxos: entries.flatMap((entry, index) =>
            entry.address === scope.address
              ? [
                  {
                    outRef: txHash + "#" + index.toString(),
                    outputCbor: outputs.get(index).to_canonical_cbor_hex(),
                    datumCbor: CML.PlutusData.from_cbor_hex(
                      entry.datumCbor,
                    ).to_canonical_cbor_hex(),
                    referenceScriptCbor: null,
                  },
                ]
              : [],
          ),
        })),
        historyUnits: request.historyUnits,
        history: request.historyUnits.map((unit) => ({
          unit,
          fromGenesis: true,
          completeThroughPointId: cursor.pointId,
          transactionHashes: [txHash],
        })),
        transactions: [
          {
            txHash,
            bodyCbor: body.to_cbor_hex(),
            witnessSetCbor:
              CML.TransactionWitnessSet.new().to_canonical_cbor_hex(),
            redeemersCbor: null,
            isValid: true,
            inclusionPoint: included,
            confirmationDepth: 31,
            resolvedInputs: [
              {
                outRef: "31".repeat(32) + "#0",
                outputCbor: spent,
                datumCbor: null,
                referenceScriptCbor: null,
              },
            ],
            resolvedReferenceInputs: [],
          },
        ],
      } satisfies FraudProofRawL1Snapshot,
      pending: [],
    }),
  };
  // Only fields consumed by raw event capture are supplied; this does not claim
  // that a deployment manifest or an actual Cardano transaction was admitted.
  const binding = {
    network: "Preprod",
    releaseFinality: finality,
    resolvedContracts: {
      hubOraclePolicyId: hubPolicy,
      contracts: {
        transitionTrace: { history: TRANSITION_HISTORY_FIXTURE_PARAMETERS },
      },
    },
    definition: { headerHash: fixture.block.headerHash },
  } as Parameters<typeof captureTransitionTraceL1Events>[0]["binding"];
  return captureTransitionTraceL1Events({ binding, authority });
};
