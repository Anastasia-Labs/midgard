import {
  decodeMidgardMintFieldPreimage,
  decodeMidgardNativeByteListPreimage,
  decodeMidgardVersionedScriptListPreimage,
  hashMidgardVersionedScript,
} from "@al-ft/midgard-core/codec";
import { CML } from "@lucid-evolution/lucid";

import {
  copyBuffer,
  failDecode,
  HASH28_LENGTH,
} from "./codec.copy-native-tx-compact.js";
import type {
  MidgardCredentialHash,
  MidgardLedgerMint,
  MidgardLedgerMintAsset,
  MidgardLedgerScriptWitness,
  MidgardLedgerVKeyWitness,
  MidgardScriptHash,
} from "./types.js";

export const decodeObserverHashes = (
  preimageCbor: Uint8Array,
): MidgardScriptHash[] =>
  decodeMidgardNativeByteListPreimage(
    preimageCbor,
    "native.required_observers",
  ).map((observerBytes, index) => {
    if (observerBytes.length === HASH28_LENGTH) {
      return copyBuffer(observerBytes);
    }
    const credential = CML.Credential.from_cbor_bytes(observerBytes);
    if (credential.kind() !== CML.CredentialKind.Script) {
      failDecode(
        "required observer credential must be a script credential",
        `native.required_observers[${index}]`,
      );
    }
    return Buffer.from(credential.as_script()!.to_raw_bytes());
  });

export const decodeVKeyWitnesses = (
  preimageCbor: Uint8Array,
): {
  readonly vkeyWitnesses: readonly MidgardLedgerVKeyWitness[];
  readonly witnessKeyHashes: readonly MidgardCredentialHash[];
} => {
  const witnessBytes = decodeMidgardNativeByteListPreimage(
    preimageCbor,
    "native.addr_tx_wits",
  );
  const vkeyWitnesses: MidgardLedgerVKeyWitness[] = [];
  const witnessKeyHashes: MidgardCredentialHash[] = [];
  const seenKeyHashes = new Set<string>();

  for (let index = 0; index < witnessBytes.length; index += 1) {
    const decoded = decodeVKeyWitnessWithCml(witnessBytes[index], index);
    const keyHash = decoded.keyHash;
    const keyHashHex = keyHash.toString("hex");
    if (!seenKeyHashes.has(keyHashHex)) {
      seenKeyHashes.add(keyHashHex);
      witnessKeyHashes.push(keyHash);
    }
    vkeyWitnesses.push(decoded);
  }

  return { vkeyWitnesses, witnessKeyHashes };
};

const decodeVKeyWitnessWithCml = (
  witnessBytes: Uint8Array,
  index: number,
): MidgardLedgerVKeyWitness => {
  const witness = CML.Vkeywitness.from_cbor_bytes(witnessBytes);
  try {
    const vkey = witness.vkey();
    try {
      const keyHash = vkey.hash();
      try {
        const signature = witness.ed25519_signature();
        try {
          return {
            index,
            keyHash: Buffer.from(keyHash.to_raw_bytes()),
            vkey: Buffer.from(vkey.to_raw_bytes()),
            signature: Buffer.from(signature.to_raw_bytes()),
          };
        } finally {
          signature.free();
        }
      } finally {
        keyHash.free();
      }
    } finally {
      vkey.free();
    }
  } finally {
    witness.free();
  }
};

const scriptHash = (script: MidgardLedgerScriptWitness["script"]): Buffer =>
  Buffer.from(hashMidgardVersionedScript(script), "hex");

export const decodeScriptWitnesses = (
  preimageCbor: Uint8Array,
): {
  readonly scriptWitnesses: readonly MidgardLedgerScriptWitness[];
  readonly nativeScriptHashes: readonly MidgardScriptHash[];
  readonly plutusScriptHashes: readonly MidgardScriptHash[];
} => {
  const scripts = decodeMidgardVersionedScriptListPreimage(
    preimageCbor,
    "native.script_tx_wits",
  );
  const scriptWitnesses: MidgardLedgerScriptWitness[] = [];
  const nativeScriptHashes: MidgardScriptHash[] = [];
  const plutusScriptHashes: MidgardScriptHash[] = [];
  for (let index = 0; index < scripts.length; index += 1) {
    const script = scripts[index];
    const hash = scriptHash(script);
    scriptWitnesses.push({ index, hash, script });
    if (script.language === "NativeCardano") {
      nativeScriptHashes.push(hash);
    } else {
      plutusScriptHashes.push(hash);
    }
  }
  return { scriptWitnesses, nativeScriptHashes, plutusScriptHashes };
};

/**
 * §5.6: field 5 is the enveloped list of per-policy items. The §5.3 decoder
 * enforces policy-id and asset-name ordering, rejects duplicates, an assetless
 * policy and a zero quantity, and requires the 28-byte policy id — so those
 * checks have exactly one home, shared with the producer's twin. An empty mint
 * is `80`, like every other field.
 */
export const decodeMint = (preimageCbor: Uint8Array): MidgardLedgerMint => {
  let items;
  try {
    items = decodeMidgardMintFieldPreimage(preimageCbor);
  } catch (e) {
    return failDecode(
      "native.mint is not a canonical \u00a75.6 mint field preimage",
      String(e),
    );
  }
  const assets: MidgardLedgerMintAsset[] = [];
  for (const policy of items) {
    for (const asset of policy.assets) {
      assets.push({
        policyId: copyBuffer(policy.policyId),
        assetName: copyBuffer(asset.assetName),
        quantity: asset.quantity,
      });
    }
  }
  return { assets };
};
