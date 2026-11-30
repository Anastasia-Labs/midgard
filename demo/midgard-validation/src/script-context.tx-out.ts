/**
 * The script context's `TxOut` Data: address, value, datum and reference
 * script, in either address encoding.
 */
import {
  type DecodedMidgardAddress,
  decodeMidgardAddressBytes,
  hashMidgardVersionedScript,
  type MidgardCredential,
  type MidgardTxOutput,
} from "@al-ft/midgard-core/codec";

import { plutusDataFromCborIterative } from "./plutus-data-iterative.decode.js";
import {
  type Data,
  DataB,
  DataConstr,
  DataI,
  DataMap,
  type KV,
} from "./uplc-data.js";

export type ScriptContextAddressEncoding = "cardano" | "midgard";

export type ScriptMintValue = ReadonlyMap<string, ReadonlyMap<string, bigint>>;

export const constr = (index: number, fields: Data[]): DataConstr =>
  new DataConstr(index, fields);
export const bytes = (hex: string): DataB => new DataB(Buffer.from(hex, "hex"));
export const none = (): DataConstr => constr(1, []);
export const some = (value: Data): DataConstr => constr(0, [value]);

const compareHex = (left: string, right: string): number =>
  left < right ? -1 : left > right ? 1 : 0;

const credentialData = (credential: MidgardCredential): DataConstr =>
  constr(credential.kind === "PubKey" ? 0 : 1, [
    new DataB(Uint8Array.from(credential.hash)),
  ]);

const stakingCredentialData = (
  credential: MidgardCredential | undefined,
): DataConstr =>
  credential === undefined
    ? none()
    : some(constr(0, [credentialData(credential)]));

const addressData = (
  output: MidgardTxOutput,
  encoding: ScriptContextAddressEncoding,
  decodedAddress?: DecodedMidgardAddress,
): DataConstr => {
  const decoded = decodedAddress ?? decodeMidgardAddressBytes(output.address);
  const constructor = encoding === "midgard" && decoded.protected ? 1 : 0;
  return constr(constructor, [
    credentialData(decoded.paymentCredential),
    stakingCredentialData(decoded.stakeCredential),
  ]);
};

/** Policies and asset names ordered by their bytes. */
export const multiAssetPairs = (assets: ScriptMintValue): KV<Data, Data>[] =>
  [...assets.entries()]
    .sort(([left], [right]) => compareHex(left, right))
    .map(([policyId, names]) => ({
      fst: bytes(policyId),
      snd: new DataMap(
        [...names.entries()]
          .sort(([left], [right]) => compareHex(left, right))
          .map(([name, quantity]) => ({
            fst: bytes(name),
            snd: new DataI(quantity),
          })),
      ),
    }));

const valueData = (output: MidgardTxOutput): DataMap<Data, Data> => {
  const coin = output.value.lovelace;
  return new DataMap([
    ...(coin === 0n
      ? []
      : [
          {
            fst: bytes(""),
            snd: new DataMap([{ fst: bytes(""), snd: new DataI(coin) }]),
          },
        ]),
    ...multiAssetPairs(output.value.assets),
  ]);
};

const datumData = (
  output: MidgardTxOutput,
  decodedInlineDatum?: Data,
): DataConstr =>
  output.datum === undefined
    ? constr(0, [])
    : constr(2, [
        decodedInlineDatum ?? plutusDataFromCborIterative(output.datum.cbor),
      ]);

/** A `TxOut`'s value, datum and reference-script fields. */
const txOutFields = (
  output: MidgardTxOutput,
  referenceScriptHash: string | undefined,
  decodedInlineDatum: Data | undefined,
): Data[] => [
  valueData(output),
  datumData(output, decodedInlineDatum),
  referenceScriptHash === undefined ? none() : some(bytes(referenceScriptHash)),
];

/**
 * `referenceScriptHash` names the reference script by its hash, which is all
 * a `TxOut` carries of it; when omitted it is the hash of `output.script_ref`.
 */
export const scriptContextTxOutData = (
  output: MidgardTxOutput,
  addressEncoding: ScriptContextAddressEncoding,
  referenceScriptHash: string | undefined = output.script_ref === undefined
    ? undefined
    : hashMidgardVersionedScript(output.script_ref),
  decodedAddress?: DecodedMidgardAddress,
  decodedInlineDatum?: Data,
): DataConstr =>
  constr(0, [
    addressData(output, addressEncoding, decodedAddress),
    ...txOutFields(output, referenceScriptHash, decodedInlineDatum),
  ]);

/**
 * `scriptContextTxOutData` in both address encodings, as Data that shares
 * every object but the address: the same object when the address is not
 * protected, since the two encodings then agree.
 */
export const scriptContextTxOutDataByEncoding = (
  output: MidgardTxOutput,
  referenceScriptHash: string | undefined,
  decodedInlineDatum: Data | undefined,
): Readonly<Record<ScriptContextAddressEncoding, DataConstr>> => {
  const decoded = decodeMidgardAddressBytes(output.address);
  const fields = txOutFields(output, referenceScriptHash, decodedInlineDatum);
  const cardano = constr(0, [
    addressData(output, "cardano", decoded),
    ...fields,
  ]);
  return {
    cardano,
    midgard: decoded.protected
      ? constr(0, [addressData(output, "midgard", decoded), ...fields])
      : cardano,
  };
};
