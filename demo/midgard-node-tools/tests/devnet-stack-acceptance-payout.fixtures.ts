import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKUsers from "@al-ft/midgard-sdk/users";
import {
  assetsToValue,
  CML,
  credentialToAddress,
  Data,
  datumToHash,
  type TxOutput,
  utxoToTransactionOutput,
} from "@lucid-evolution/lucid";
import { addressDataToBech32 } from "mg-sequencer/commands/withdrawal-utils";

import type {
  AcceptanceCanonicalTransaction,
  AcceptanceOutRef,
  AcceptancePayoutConfig,
  AcceptancePayoutInput,
} from "../src/devnet-stack/acceptance-payout-types.js";

export const hash = (byte: string) => byte.repeat(32);
const withdrawalPolicy = "31".repeat(28);
const withdrawalRetirementHash = "32".repeat(28);
const payment = {
  paymentCredential: { PublicKeyCredential: ["41".repeat(28)] },
  stakeCredential: null,
} satisfies SDK.AddressData;
const withdrawalAddress = credentialToAddress("Custom", {
  type: "Script",
  hash: withdrawalPolicy,
});
export const beneficiaryAddress = addressDataToBech32("Custom", payment);
const feeAddress = credentialToAddress("Custom", {
  type: "Key",
  hash: "42".repeat(28),
});
export const target = {
  lovelace: 9_007_199_254_740_993n,
  ["55".repeat(28) + "ab"]: 9_007_199_254_740_995n,
};
export const config: AcceptancePayoutConfig = {
  network: "Custom",
  withdrawalPolicyId: withdrawalPolicy,
  withdrawalAddress,
  withdrawalRetirementScriptHash: withdrawalRetirementHash,
  confirmationDepth: 2160n,
  maxTransactionBytes: 16_384,
  maxLineageTransactions: 8,
};

export const transaction = (
  inputs: readonly AcceptanceOutRef[],
  outputs: readonly TxOutput[],
  mint: Record<string, bigint> = {},
  redeemers: readonly [CML.RedeemerTag, number, string][] = [],
  referenceInputs: readonly AcceptanceOutRef[] = [],
  withdrawals: readonly string[] = [],
): AcceptanceCanonicalTransaction => {
  const allocated: { free(): void }[] = [];
  const own = <T extends { free(): void }>(value: T) => {
    allocated.push(value);
    return value;
  };
  try {
    const ins = own(CML.TransactionInputList.new());
    for (const input of inputs)
      ins.add(
        own(
          CML.TransactionInput.new(
            own(CML.TransactionHash.from_hex(input.txHash)),
            BigInt(input.outputIndex),
          ),
        ),
      );
    const outs = own(CML.TransactionOutputList.new());
    for (const output of outputs)
      outs.add(
        own(
          typeof output.datumHash !== "string"
            ? utxoToTransactionOutput({
                ...output,
                txHash: hash("00"),
                outputIndex: 0,
              })
            : CML.TransactionOutput.new(
                own(CML.Address.from_bech32(output.address)),
                own(assetsToValue(output.assets)),
                CML.DatumOption.new_hash(
                  own(CML.DatumHash.from_hex(output.datumHash)),
                ),
              ),
        ),
      );
    const body = own(CML.TransactionBody.new(ins, outs, 200_000n));
    if (referenceInputs.length > 0) {
      const references = own(CML.TransactionInputList.new());
      for (const input of referenceInputs)
        references.add(
          own(
            CML.TransactionInput.new(
              own(CML.TransactionHash.from_hex(input.txHash)),
              BigInt(input.outputIndex),
            ),
          ),
        );
      body.set_reference_inputs(references);
    }
    if (Object.keys(mint).length > 0) {
      const values = own(CML.Mint.new());
      for (const [unit, quantity] of Object.entries(mint))
        values.set(
          own(CML.ScriptHash.from_hex(unit.slice(0, 56))),
          own(CML.AssetName.from_hex(unit.slice(56))),
          quantity,
        );
      body.set_mint(values);
    }
    if (withdrawals.length > 0) {
      const wMap = own(CML.MapRewardAccountToCoin.new());
      for (const scriptHash of withdrawals)
        wMap.insert(
          own(
            CML.RewardAddress.new(
              0,
              own(
                CML.Credential.new_script(
                  own(CML.ScriptHash.from_hex(scriptHash)),
                ),
              ),
            ),
          ),
          0n,
        );
      body.set_withdrawals(wMap);
    }
    const witness = own(CML.TransactionWitnessSet.new());
    if (redeemers.length > 0) {
      const map = own(CML.MapRedeemerKeyToRedeemerVal.new());
      for (const [tag, index, raw] of redeemers)
        map.insert(
          own(CML.RedeemerKey.new(tag, BigInt(index))),
          own(
            CML.RedeemerVal.new(
              own(CML.PlutusData.from_cbor_hex(raw)),
              own(CML.ExUnits.new(1n, 1n)),
            ),
          ),
        );
      witness.set_redeemers(
        own(CML.Redeemers.new_map_redeemer_key_to_redeemer_val(map)),
      );
    }
    const tx = own(CML.Transaction.new(body, witness, true));
    const txHash = own(CML.hash_transaction(body)).to_hex();
    return {
      canonicalDepth: 2160n,
      observed: {
        txHash,
        spentInputs: inputs,
        referenceInputs,
        transactionIndex: 0,
        transactionCbor: tx.to_cbor_hex(),
        blockPoint: { headerHash: hash("77"), slot: 100, blockNo: 100 },
        selectedChainTip: { id: hash("78"), slot: 5000, height: 2259 },
      },
    };
  } finally {
    for (const item of allocated.reverse()) item.free();
  }
};
const fee = { address: feeAddress, assets: { lovelace: 2_000_000n } };

export const payoutFixture = (
  options: {
    nonceByte?: string;
    external?: boolean;
    orderMoves?: number;
    corruptOrder?: boolean;
    corruptOrderValue?: boolean;
    wrongAddress?: boolean;
    wrongValue?: boolean;
    extraAsset?: boolean;
    wrongOrderInputIndex?: boolean;
    wrongOutputIndex?: boolean;
    wrongBurn?: boolean;
    refundPurpose?: boolean;
    datum?: SDK.CardanoDatum;
  } = {},
): AcceptancePayoutInput & {
  externalPublication?: AcceptanceCanonicalTransaction;
} => {
  const nonce = { txHash: hash(options.nonceByte ?? "11"), outputIndex: 2 };
  const eventId = { transactionId: nonce.txHash, outputIndex: 2n };
  const body: SDK.WithdrawalBody = {
    l2_outref: { transactionId: hash("12"), outputIndex: 3n },
    l2_owner: "41".repeat(28),
    l2_value: SDKUsers.assetsToValue(target),
    l1_address: payment,
    l1_datum: options.datum ?? "NoDatum",
  };
  const payload: SDKUsers.EventHistoryPayload = {
    WithdrawalPayload: {
      event: {
        id: eventId,
        info: { body, signature: ["99", "aa"], validity: "WithdrawalIsValid" },
      },
      refund_address: payment,
      refund_datum: "NoDatum",
    },
  };
  const payloadCbor = Data.to(payload, SDKUsers.EventHistoryPayload);
  const eventKey = datumToHash(Data.to(eventId, SDK.OutputReference));
  const externalDatum = Data.to(
    {
      event_key: eventKey,
      event_payload: Data.from(payloadCbor),
      reclaim_auth: { PublicKeyCredential: ["41".repeat(28)] },
    },
    SDKUsers.EventHistoryData,
  );
  const externalPublication = options.external
    ? transaction(
        [{ txHash: hash("66"), outputIndex: Number(eventId.outputIndex) }],
        [
          {
            address: withdrawalAddress,
            assets: { lovelace: 2_000_000n },
            datum: externalDatum,
          },
        ],
      )
    : undefined;
  const node: SDKUsers.EventHistoryNode = {
    position: { Key: [eventKey] },
    next: null,
    protected_until: 0n,
    payload: {
      Order: {
        facts: {
          event_id: eventId,
          inclusion_time: 0n,
          location: options.external
            ? { External: { storage_datum_hash: datumToHash(externalDatum) } }
            : { Inline: { payload } },
          structural_lovelace: 2_000_000n,
          structural_refund_key: "41".repeat(28),
        },
      },
    },
  };
  const order = transaction(
    [nonce],
    [
      {
        address: withdrawalAddress,
        assets: { lovelace: 2_000_000n, [withdrawalPolicy + eventKey]: 1n },
        datum: Data.to(node, SDKUsers.EventHistoryNode),
      },
    ],
    {},
    [],
    externalPublication === undefined
      ? []
      : [{ txHash: externalPublication.observed.txHash, outputIndex: 0 }],
  );
  if (typeof node.payload !== "object" || !("Order" in node.payload))
    throw new Error("fixture Order payload missing");
  const originalFacts = node.payload.Order.facts;
  let orderRef = { txHash: order.observed.txHash, outputIndex: 0 };
  const orderSuccessors: AcceptanceCanonicalTransaction[] = [];
  for (let index = 0; index < (options.orderMoves ?? 0); index++) {
    const moved: SDKUsers.EventHistoryNode = {
      ...node,
      next: hash((index + 20).toString(16).padStart(2, "0")),
      protected_until: BigInt(index + 1),
      ...(options.corruptOrder
        ? {
            payload: {
              Order: {
                facts: { ...originalFacts, inclusion_time: 1n },
              },
            },
          }
        : {}),
    };
    const successor = transaction(
      [orderRef, { txHash: hash("00"), outputIndex: 0 }],
      [
        fee,
        {
          address: withdrawalAddress,
          assets: {
            lovelace: options.corruptOrderValue ? 2_000_001n : 2_000_000n,
            [withdrawalPolicy + eventKey]: 1n,
          },
          datum: Data.to(moved, SDKUsers.EventHistoryNode),
        },
      ],
    );
    orderSuccessors.push(successor);
    orderRef = { txHash: successor.observed.txHash, outputIndex: 1 };
  }
  const orderUnit = withdrawalPolicy + eventKey;
  const paidAssets = {
    ...target,
    ...(options.wrongValue ? { lovelace: target.lovelace - 1n } : {}),
    ...(options.extraAsset ? { ["56".repeat(28)]: 1n } : {}),
  };
  const datum = body.l1_datum;
  const outputDatum =
    typeof datum === "object" && "InlineDatum" in datum
      ? { datum: Data.to(datum.InlineDatum.data) }
      : typeof datum === "object" && "DatumHash" in datum
        ? { datumHash: datum.DatumHash.hash }
        : {};
  // Inputs sorted lexicographically: 00...#0 is index 0, orderRef is index 1.
  const settlement = transaction(
    [orderRef, { txHash: hash("00"), outputIndex: 0 }],
    [
      fee,
      {
        address: options.wrongAddress ? feeAddress : beneficiaryAddress,
        assets: paidAssets,
        ...outputDatum,
      },
    ],
    options.wrongBurn ? {} : { [orderUnit]: -1n },
    [
      [
        CML.RedeemerTag.Reward,
        0,
        Data.to(
          {
            hub_reference_index: 0n,
            action: {
              SettleWithdrawals: {
                confirmed_reference_index: 1n,
                segments: [
                  {
                    predecessor_input_index: 0n,
                    predecessor_output_index: 0n,
                    removed_input_indices: [
                      options.wrongOrderInputIndex ? 0n : 1n,
                    ],
                  },
                ],
                items: [
                  {
                    funds_output_index: options.wrongOutputIndex ? 0n : 1n,
                    block_index: 0n,
                    external_reference_index: null,
                    proof: [],
                    purpose: options.refundPurpose
                      ? {
                          RefundInvalid: {
                            validity: "IncorrectWithdrawalSignature",
                          },
                        }
                      : "DirectPayout",
                  },
                ],
                block_proofs: [
                  {
                    block_proof: {
                      withdrawals_root: hash("aa"),
                      forced_transactions_root: SDK.EMPTY_MERKLE_TREE_ROOT,
                      path_bits: 0n,
                      siblings: [],
                      prefix_peaks: [],
                      tail_bag: "00".repeat(32),
                    },
                    phas_root: hash("aa"),
                    count: 1n,
                  },
                ],
              },
            },
          },
          SDKUsers.EventHistoryRetirementArgs,
        ),
      ],
    ],
    [],
    [withdrawalRetirementHash],
  );
  return {
    record: {
      user: "userA",
      l2OutRef: `${body.l2_outref.transactionId}#3`,
      l1Address: beneficiaryAddress,
      txHash: order.observed.txHash,
      withdrawalEventId: Data.to(eventId, SDK.OutputReference),
      l2Value: Object.fromEntries(
        Object.entries(target).map(([key, amount]) => [key, amount.toString()]),
      ),
    },
    order,
    orderSuccessors,
    settlement,
    ...(options.external ? { externalDatum, externalPublication } : {}),
  };
};
