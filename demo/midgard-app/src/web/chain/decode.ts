/** Reads Midgard and Cardano bytes into plain values the page can show. */
import { decodeMidgardTxOutput } from "@al-ft/lucid-midgard";
import {
  computeMidgardNativeTxId,
  decodeMidgardNativeByteListPreimage,
  decodeMidgardNativeTxFullFromCanonicalCbor,
  decodeMidgardSpendInputItem,
} from "@al-ft/midgard-core/codec";
import { CML } from "@lucid-evolution/lucid";

export type Token = {
  readonly policyId: string;
  readonly nameHex: string;
  readonly quantity: bigint;
};

export type TransactionOutput = {
  readonly address: string;
  readonly lovelace: bigint;
  readonly tokens: readonly Token[];
  /** Pays back a key that signed: change, or a payment to oneself. */
  readonly returned: boolean;
};

export type OutputReference = {
  readonly txHash: string;
  readonly outputIndex: number;
};

export type DecodedTransaction = {
  readonly txHash: string;
  readonly inputs: readonly OutputReference[];
  readonly outputs: readonly TransactionOutput[];
  readonly fee: bigint;
  readonly byteLength: number;
  /** Lovelace that changed hands; all of it when none did. */
  readonly moved: bigint;
  /** Hashes of the keys that signed. */
  readonly signers: readonly string[];
};

/** The key that spends from an address; undefined when a script does. */
export const spendingKeyHash = (address: string): string | undefined =>
  CML.Address.from_bech32(address).payment_cred()?.as_pub_key()?.to_hex();

const readOutput = (
  outputCbor: Uint8Array,
  signers: readonly string[],
): TransactionOutput => {
  const { address, assets } = decodeMidgardTxOutput(outputCbor);
  const { lovelace = 0n, ...tokens } = assets;
  const key = spendingKeyHash(address);
  return {
    address,
    lovelace,
    returned: key !== undefined && signers.includes(key),
    tokens: Object.entries(tokens).map(([unit, quantity]) => ({
      policyId: unit.slice(0, 56),
      nameHex: unit.slice(56),
      quantity,
    })),
  };
};

export const decodeTransaction = (txHex: string): DecodedTransaction => {
  const bytes = Buffer.from(txHex, "hex");
  const tx = decodeMidgardNativeTxFullFromCanonicalCbor(bytes);
  const signers = decodeMidgardNativeByteListPreimage(
    tx.witnessSet.addrTxWitsPreimageCbor,
    "signatures",
  ).map((item) => CML.Vkeywitness.from_cbor_bytes(item).vkey().hash().to_hex());
  const outputs = decodeMidgardNativeByteListPreimage(
    tx.body.outputsPreimageCbor,
    "outputs",
  ).map((output) => readOutput(output, signers));
  const away = outputs.filter(({ returned }) => !returned);
  return {
    txHash: computeMidgardNativeTxId(tx).toString("hex"),
    inputs: decodeMidgardNativeByteListPreimage(
      tx.body.spendInputsPreimageCbor,
      "spend inputs",
    ).map((item) => {
      const { txId, outputIndex } = decodeMidgardSpendInputItem(item);
      return { txHash: Buffer.from(txId).toString("hex"), outputIndex };
    }),
    outputs,
    moved: (away.length === 0 ? outputs : away).reduce(
      (sum, { lovelace }) => sum + lovelace,
      0n,
    ),
    fee: tx.body.fee,
    byteLength: bytes.length,
    signers,
  };
};

/** CIP-30 gives addresses as hex and a balance as CBOR. */
export const cardanoAddress = (hex: string): string =>
  CML.Address.from_hex(hex).to_bech32();

export const cardanoBalance = (valueCbor: string): bigint =>
  CML.Value.from_cbor_hex(valueCbor).coin();

/**
 * The wallet's coins with the most ada, as many as fit in one request. A coin
 * full of tokens can be thousands of characters long, so both limits matter.
 */
export const largestCoins = (
  utxos: readonly string[],
  maxCount: number,
  maxLength: number,
): readonly string[] => {
  const chosen: string[] = [];
  let length = 0;
  const byAda = utxos
    .map((cbor) => ({
      cbor,
      lovelace: CML.TransactionUnspentOutput.from_cbor_hex(cbor)
        .output()
        .amount()
        .coin(),
    }))
    .sort((left, right) => (left.lovelace < right.lovelace ? 1 : -1));
  for (const { cbor } of byAda) {
    if (chosen.length === maxCount) break;
    if (length + cbor.length > maxLength) continue;
    chosen.push(cbor);
    length += cbor.length;
  }
  return chosen;
};
