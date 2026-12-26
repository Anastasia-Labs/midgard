import {
  encodeMidgardSpendInputItem,
  encodeMidgardTxOutput,
  midgardAddressFromText,
} from "@al-ft/midgard-core/codec";
import { CML, Data } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import {
  addressDataFromBech32,
  OutputReference,
  Value,
} from "../../src/common.js";
import { type WithdrawalBody, WithdrawalInfo } from "../../src/ledger-state.js";
import { signWithdrawalBody } from "../../src/withdrawal-signature.js";

const wallet = (seedByte: number) => {
  const key = CML.PrivateKey.from_normal_bytes(Buffer.alloc(32, seedByte));
  const keyHash = key.to_public().hash();
  return {
    key,
    owner: keyHash.to_hex(),
    address: CML.EnterpriseAddress.new(0, CML.Credential.new_pub_key(keyHash))
      .to_address()
      .to_bech32(),
  };
};

/**
 * A withdrawal order whose signature checks out, and the 7 ADA L2 output it
 * names. The wallet of `signer` signs it and names itself the owner; the
 * output belongs to the wallet of `holder`. When they differ, the order is
 * the one anybody can post against somebody else's output.
 */
export const signedWithdrawal = (
  options: {
    readonly txId?: string;
    readonly signer?: number;
    readonly holder?: number;
  } = {},
) => {
  const { txId = "ab".repeat(32), signer = 0x31, holder = signer } = options;
  const { key, owner, address } = wallet(signer);
  const value: Value = new Map([["", new Map([["", 7_000_000n]])]]);
  const l2OutRef = { transactionId: txId, outputIndex: 0n };
  const l1Address = Effect.runSync(addressDataFromBech32(address));
  const body: WithdrawalBody = {
    l2_outref: l2OutRef,
    l2_owner: owner,
    l2_value: value,
    l1_address: l1Address,
    l1_datum: "NoDatum",
  };
  const holderAddress = wallet(holder).address;
  return {
    holderAddress,
    l2OutRefCbor: Data.to(l2OutRef, OutputReference),
    order: {
      l2Owner: owner,
      l2ValueCbor: Data.to(value, Value),
      eventInfoCbor: Data.to(
        {
          body,
          signature: signWithdrawalBody(key, body),
          validity: "WithdrawalIsValid",
        },
        WithdrawalInfo,
      ),
      ledgerOutRef: encodeMidgardSpendInputItem({
        txId: Buffer.from(txId, "hex"),
        outputIndex: 0,
      }),
    },
    output: encodeMidgardTxOutput({
      address: midgardAddressFromText(holderAddress),
      value: { lovelace: 7_000_000n, assets: new Map() },
    }),
  };
};
