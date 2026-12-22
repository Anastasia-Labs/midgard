/**
 * The key that holds a person's Midgard funds. A Cardano wallet cannot sign a
 * Midgard transaction, so the key is derived from the wallet's signature over
 * one fixed message: the same wallet always opens the same account.
 */
import { CML, credentialToAddress, verifyData } from "@lucid-evolution/lucid";

import { type AppConfig } from "../../shared/api.js";
import { accountMessagePayload } from "../account-message.js";
import { UserError } from "../user-error.js";

/** What CIP-30 `signData` returns. */
export type DataSignature = {
  readonly signature: string;
  readonly key: string;
};

export type Account = {
  /** Where the account holds funds on Midgard. */
  readonly address: string;
  readonly keyHash: string;
  /** Bech32 `ed25519_sk…`. Never leaves the page except as the user's backup. */
  readonly privateKey: string;
};

const KEY_INFO = "midgard-app l2 account key v1";

const hexBytes = (hex: string): Uint8Array<ArrayBuffer> =>
  Uint8Array.from(hex.match(/../gu) ?? [], (byte) => Number.parseInt(byte, 16));

const accountOfKey = (key: CML.PrivateKey): Account => {
  const keyHash = key.to_public().hash().to_hex();
  return {
    address: credentialToAddress("Preprod", { type: "Key", hash: keyHash }),
    keyHash,
    privateKey: key.to_bech32(),
  };
};

/**
 * The account behind one wallet signature. `signerAddress` is the hex address
 * the wallet was asked to sign with; a signature by any other key, or over any
 * other text, is refused before it can become a key.
 */
export const accountFromSignature = async (
  config: AppConfig,
  signerAddress: string,
  signed: DataSignature,
): Promise<Account> => {
  // A reward address is one header byte and the stake key's hash.
  const signerKeyHash = signerAddress.slice(2);
  let secret: Uint8Array<ArrayBuffer> | undefined;
  try {
    if (
      verifyData(
        signerAddress,
        signerKeyHash,
        accountMessagePayload(config),
        signed,
      )
    )
      secret = signatureBytes(signed.signature);
  } catch {
    // An unreadable signature gets the same answer as a wrong one.
  }
  if (secret === undefined)
    throw new UserError(
      "This wallet signed the message in a way Midgard cannot use. Please try another wallet.",
    );
  const material = await crypto.subtle.importKey("raw", secret, "HKDF", false, [
    "deriveBits",
  ]);
  const seed = await crypto.subtle.deriveBits(
    {
      name: "HKDF",
      hash: "SHA-256",
      salt: hexBytes(config.hubOraclePolicyId),
      info: new TextEncoder().encode(KEY_INFO),
    },
    material,
    256,
  );
  return accountOfKey(CML.PrivateKey.from_normal_bytes(new Uint8Array(seed)));
};

/** The Ed25519 signature inside a COSE_Sign1: its fourth and last item. */
const signatureBytes = (coseSign1: string): Uint8Array<ArrayBuffer> => {
  const bytes = hexBytes(coseSign1);
  // A 64-byte string is `58 40` and its bytes, and nothing follows it.
  if (bytes.at(-66) !== 0x58 || bytes.at(-65) !== 0x40)
    throw new Error("not a COSE_Sign1 with an Ed25519 signature");
  return bytes.slice(-64);
};

/** `known` is the account this wallet already has here; null when it has none. */
export const accountFromBackup = (
  text: string,
  known: string | null,
): Account => {
  let account: Account;
  try {
    account = accountOfKey(CML.PrivateKey.from_bech32(text.trim()));
  } catch {
    throw new UserError(
      "That is not a Midgard backup key. It starts with ed25519_sk1.",
    );
  }
  if (known !== null && account.address !== known)
    throw new UserError(
      "That key opens another Midgard account. To switch to it, forget this account here first.",
    );
  return account;
};
