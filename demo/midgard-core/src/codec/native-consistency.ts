import { encodeCbor } from "./cbor.js";
import { MidgardTxCodecError, MidgardTxCodecErrorCodes } from "./errors.js";
import { ensureHashMatch } from "./hash.js";
import type { MidgardNativeTxFull } from "./native.js";
import {
  deriveMidgardNativeTxBodyCompact,
  encodeNativeTxBodyCompactValue,
} from "./native-body.js";
import { MIDGARD_NATIVE_TX_VERSION } from "./native-constants.js";
import {
  deriveMidgardNativeTxWitnessSetCompact,
  encodeMidgardNativeTxWitnessSetCompact,
} from "./native-witness.js";

const schemaMismatch = (message: string, detail: string): never => {
  throw new MidgardTxCodecError(
    MidgardTxCodecErrorCodes.SchemaMismatch,
    message,
    detail,
  );
};

/** Verify all supplied commitments and return the checked witness bytes. */
export const verifiedNativeTxWitnessSetCbor = (
  tx: MidgardNativeTxFull,
): Buffer => {
  if (tx.version !== MIDGARD_NATIVE_TX_VERSION) {
    schemaMismatch("Unsupported Midgard native tx version", `${tx.version}`);
  }
  if (tx.compact.version !== tx.version) {
    schemaMismatch(
      "transaction_full.version must match transaction_compact.version",
      `${tx.version} != ${tx.compact.version}`,
    );
  }
  if (tx.compact.validity !== tx.validity) {
    schemaMismatch(
      "transaction.validity must match transaction_compact.validity",
      `${tx.validity} != ${tx.compact.validity}`,
    );
  }

  const encodedBodyCompact = encodeCbor(
    encodeNativeTxBodyCompactValue(deriveMidgardNativeTxBodyCompact(tx.body)),
  );
  const encodedCompactBody = encodeCbor(
    encodeNativeTxBodyCompactValue(tx.compact.transactionBody),
  );

  if (!encodedBodyCompact.equals(encodedCompactBody)) {
    throw new MidgardTxCodecError(
      MidgardTxCodecErrorCodes.HashMismatch,
      "transaction_compact.transaction_body must match the derived compact body",
    );
  }

  const witnessSetCompactCbor = encodeMidgardNativeTxWitnessSetCompact(
    deriveMidgardNativeTxWitnessSetCompact(tx.witnessSet),
  );
  ensureHashMatch(
    tx.compact.transactionWitnessSetHash,
    witnessSetCompactCbor,
    "transaction_compact.transaction_witness_set_hash",
  );
  return witnessSetCompactCbor;
};

export const verifyMidgardNativeTxFullConsistency = (
  tx: MidgardNativeTxFull,
): void => {
  verifiedNativeTxWitnessSetCbor(tx);
};
