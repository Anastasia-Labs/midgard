/** Bulk emulator fixtures need the ledger outputs only. Publication gates
 * build and measure signed transactions with publishPlainReferenceScriptUtxo. */
import {
  applyDoubleCborEncoding,
  calculateMinLovelaceFromUTxO,
  credentialToAddress,
  type Emulator,
  Lucid,
  type Script,
  scriptHashToCredential,
  type UTxO,
} from "@lucid-evolution/lucid";

import { network } from "./blueprints.js";

export const parkAddress = credentialToAddress(
  network,
  scriptHashToCredential("2f".repeat(28)),
);
export const plainReferenceLovelace = 20_000_000n;

/** Distinct from genesis (`00..`) and script-decode (`5d..`) reference hashes.
 * Each script gets its own txHash with `outputIndex: 0` so CBOR reference-input
 * encoding matches real single-script publications (1-byte `0x00`, never 2-byte
 * `0x18 <idx>` for `outputIndex >= 24`). */
const DIRECT_REFERENCE_TX_PREFIX = "5e".repeat(28);

const nextSlotByEmulator = new WeakMap<Emulator, number>();

const allocateReferenceTxHash = (emulator: Emulator): string => {
  let slot = nextSlotByEmulator.get(emulator);
  if (slot === undefined) {
    slot = 0;
    for (const key of Object.keys(emulator.ledger)) {
      if (key.startsWith(DIRECT_REFERENCE_TX_PREFIX)) {
        const existing = Number.parseInt(
          key.slice(
            DIRECT_REFERENCE_TX_PREFIX.length,
            DIRECT_REFERENCE_TX_PREFIX.length + 8,
          ),
          16,
        );
        if (Number.isInteger(existing) && existing >= slot) slot = existing + 1;
      }
    }
  }
  nextSlotByEmulator.set(emulator, slot + 1);
  return `${DIRECT_REFERENCE_TX_PREFIX}${slot.toString(16).padStart(8, "0")}`;
};

/** Returns the underlying `Emulator` if `lucid` uses one. */
export const emulatorOf = (
  lucid: Awaited<ReturnType<typeof Lucid>>,
): Emulator | undefined => {
  const provider = lucid.config().provider as Partial<Emulator> | undefined;
  return provider !== undefined &&
    typeof provider.ledger === "object" &&
    provider.ledger !== null &&
    typeof provider.awaitBlock === "function"
    ? (provider as Emulator)
    : undefined;
};

export const placePlainReferenceScriptUtxo = (
  emulator: Emulator,
  script: Script,
): UTxO => {
  const utxo: UTxO = {
    txHash: allocateReferenceTxHash(emulator),
    outputIndex: 0,
    address: parkAddress,
    datum: null,
    datumHash: null,
    scriptRef:
      script.type === "Native"
        ? script
        : {
            type: script.type,
            script: applyDoubleCborEncoding(script.script),
          },
    assets: { lovelace: plainReferenceLovelace },
  };
  const required = calculateMinLovelaceFromUTxO(
    BigInt(emulator.protocolParameters.coinsPerUtxoByte),
    utxo,
  );
  if (required > plainReferenceLovelace) utxo.assets.lovelace = required;
  emulator.ledger[`${utxo.txHash}0`] = { utxo, spent: false };
  return utxo;
};
