import { midgardLedgerOutputProofAccepts } from "@al-ft/midgard-core";
import { buildCanonicalMidgardLedgerOutputMaterial } from "@al-ft/midgard-validation/ledger-output-descriptor";

import { outputPolicySizes } from "../distinct-asset-accumulation-limit/fold.js";
import { transactionOutputTerminal } from "../transaction-output-non-canonical/transaction-output-non-canonical.js";
import { canonicalNativeOutput } from "../transition-trace/detect.authenticated-l2-transaction-source.js";

export type OrdinaryOutput = {
  readonly outputIndex: number;
  readonly bytes: Uint8Array;
  resolved: boolean;
};

export const acceptsOutput = ({
  outputIndex,
  bytes,
  resolved,
}: OrdinaryOutput): boolean => {
  const outputCbor = Buffer.from(
    bytes.buffer,
    bytes.byteOffset,
    bytes.byteLength,
  );
  const terminal = transactionOutputTerminal(outputCbor);
  if (
    !terminal ||
    terminal.datumOffset >= 0 ||
    terminal.referenceScriptItemOffset >= 0 ||
    !canonicalNativeOutput(outputCbor, "ordinary replay").equals(outputCbor)
  )
    return false;
  if (!resolved) return true;
  const { descriptor, item } = buildCanonicalMidgardLedgerOutputMaterial({
    outputIndex,
    outputCbor,
  });
  return (
    descriptor.referenceScriptLanguage === -1 &&
    BigInt(descriptor.assetCount) ===
      outputPolicySizes(outputCbor).reduce((sum, n) => sum + n, 0n) &&
    midgardLedgerOutputProofAccepts(item)
  );
};
