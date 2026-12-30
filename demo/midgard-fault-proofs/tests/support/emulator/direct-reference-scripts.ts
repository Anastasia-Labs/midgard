/** Direct emulator-ledger placement for bulk plain reference scripts (e.g. the
 * 75–115 validation-trace dispute phase/arm/context/canonical-decode helpers),
 * avoiding sequential publication transactions while computing exact min-ADA
 * from `coinsPerUtxoByte` and enforcing the 15,872-byte Van Rossem publication
 * target. Authenticated and submission-captured publications remain real signed
 * transactions. */
import {
  applyDoubleCborEncoding,
  CML,
  credentialToAddress,
  type Emulator,
  Lucid,
  PROTOCOL_PARAMETERS_DEFAULT,
  type Script,
  scriptHashToCredential,
  type UTxO,
  utxoToCore,
} from "@lucid-evolution/lucid";

import { VAN_ROSSEM_PUBLICATION_TARGET_BYTES } from "../../../src/proof-fit/van-rossem.js";
import { network } from "./blueprints.js";
import type { CompleteSignedTransactionMeasurement } from "./measurement.js";

/** Distinct from genesis (`00..`) and script-decode (`5d..`) reference hashes. */
const DIRECT_REFERENCE_TX_HASH = "5e".repeat(32);

/** Fixed non-output overhead (1 input, 1 change output, 1 vkey witness, tx
 * framing) of a single-script plain reference publication transaction. */
const PLAIN_PUBLICATION_TX_OVERHEAD_BYTES = 230;

const nextOutputIndexByEmulator = new WeakMap<Emulator, number>();

const allocateOutputIndex = (emulator: Emulator): number => {
  let index = nextOutputIndexByEmulator.get(emulator);
  if (index === undefined) {
    index = 0;
    for (const key of Object.keys(emulator.ledger)) {
      if (key.startsWith(DIRECT_REFERENCE_TX_HASH)) {
        const existing = Number(key.slice(DIRECT_REFERENCE_TX_HASH.length));
        if (Number.isInteger(existing) && existing >= index)
          index = existing + 1;
      }
    }
  }
  nextOutputIndexByEmulator.set(emulator, index + 1);
  return index;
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

const ledgerScriptRef = (script: Script): Script =>
  script.type === "Native"
    ? { type: "Native", script: script.script }
    : { type: script.type, script: applyDoubleCborEncoding(script.script) };

/** Computes the exact min-ADA (at least 20 ADA, matching real plain
 * publications) and CBOR output length for a reference-script UTxO using
 * `emulator.protocolParameters.coinsPerUtxoByte`. */
const measureReferenceOutput = (
  emulator: Emulator,
  base: Omit<UTxO, "assets">,
): Readonly<{ lovelace: bigint; outputBytes: number }> => {
  const coinsPerUtxoByte = BigInt(emulator.protocolParameters.coinsPerUtxoByte);
  let lovelace = 20_000_000n;
  let outputBytes = 0;
  for (let pass = 0; pass < 3; pass += 1) {
    const core = utxoToCore({ ...base, assets: { lovelace } });
    const output = core.output();
    try {
      outputBytes = output.to_cbor_bytes().length;
      const required = CML.min_ada_required(output, coinsPerUtxoByte);
      if (required <= lovelace) return { lovelace, outputBytes };
      lovelace = required;
    } finally {
      output.free();
      core.free();
    }
  }
  return { lovelace, outputBytes };
};

/** Places `script` as a plain reference-script UTxO directly in `emulator`'s
 * ledger at the unspendable park address with exact min-ADA from
 * `coinsPerUtxoByte`, asserting it fits the 15,872 B publication target. */
export const placePlainReferenceScriptUtxo = ({
  emulator,
  script,
  label,
}: {
  readonly emulator: Emulator;
  readonly script: Script;
  readonly label: string;
}): Readonly<{
  utxo: UTxO;
  publicationMeasurement: CompleteSignedTransactionMeasurement;
}> => {
  const scriptRef = ledgerScriptRef(script);
  const outputIndex = allocateOutputIndex(emulator);
  const base: Omit<UTxO, "assets"> = {
    txHash: DIRECT_REFERENCE_TX_HASH,
    outputIndex,
    address: credentialToAddress(
      network,
      scriptHashToCredential("2f".repeat(28)),
    ),
    datum: null,
    datumHash: null,
    scriptRef,
  };
  const { lovelace, outputBytes } = measureReferenceOutput(emulator, base);
  const estimatedBytes = outputBytes + PLAIN_PUBLICATION_TX_OVERHEAD_BYTES;
  if (estimatedBytes > VAN_ROSSEM_PUBLICATION_TARGET_BYTES) {
    throw new Error(
      `${label} reference-script publication (~${estimatedBytes.toString()} bytes) exceeds the 15,872-byte publication target`,
    );
  }
  const utxo: UTxO = {
    ...base,
    assets: { lovelace },
  };
  emulator.ledger[`${utxo.txHash}${outputIndex.toString()}`] = {
    utxo,
    spent: false,
  };
  return {
    utxo,
    publicationMeasurement: {
      completeSignedBytes: estimatedBytes,
      l1ByteMargin: PROTOCOL_PARAMETERS_DEFAULT.maxTxSize - estimatedBytes,
      executionMemory: 0n,
      executionSteps: 0n,
      inputCount: 1,
      referenceInputCount: 0,
      outputCount: 2,
      vkeyWitnessCount: 1,
      nativeScriptCount: 0,
      redeemerCount: 0,
      datumCount: 0,
      plutusV1ScriptCount: 0,
      plutusV2ScriptCount: 0,
      plutusV3ScriptCount: 0,
    },
  };
};
