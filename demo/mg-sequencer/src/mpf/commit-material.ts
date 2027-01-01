/**
 * Submit checking prepares the Phase A candidate and the independent root
 * leaves once. After Phase B the pending pool no longer needs the candidate.
 * Only the leaves and a certificate for the accepted bytes go to the delta
 * cache, which startup clears before any commit reads it.
 */
import { deserialize, serialize } from "node:v8";

import type { MidgardNativeTxFull } from "@al-ft/midgard-core/codec";
import { computeMidgardNativeTxFullHashFromCanonicalCbor } from "@al-ft/midgard-core/codec";
import { encodeValidatedTransactionRootValue } from "@al-ft/midgard-sdk/core";
import { LedgerColumns } from "@al-ft/midgard-validation/ledger";
import { createCanonicalMidgardLedgerDescriptorResolver } from "@al-ft/midgard-validation/ledger-output-descriptor";
import type { PhaseAValidatedTx } from "@al-ft/midgard-validation/types";

import {
  admissionCertRulesKey,
  admissionRulesKey,
} from "./admission-rules-key.js";
import type { AdmittedTxValidationCert } from "./admission-validation-cert.js";
import {
  decodeCheckedCandidate,
  encodeCheckedCandidate,
} from "./checked-candidate.js";

export type CommitMaterial = {
  /** The transaction's value in the block's transaction root. */
  readonly rootValue: Buffer;
  /** Its Phase A candidate, encoded by `encodeCheckedCandidate`. */
  readonly candidate: Buffer;
  /** Rules actually checked by Phase A, before any fee activation in the queue. */
  readonly phaseARulesKey: string;
  /** The UTxO-trie leaf value of each produced output, by output index. */
  readonly leaves: readonly Buffer[];
};

// One bounded resolver per submit worker. Only the output index and exact
// output bytes determine a leaf, independent of its transaction or ledger.
const outputDescriptor = createCanonicalMidgardLedgerDescriptorResolver();

/**
 * The material of a transaction that passed Phase A as `candidate`; `nativeTx`
 * is the canonical decode of its bytes that passed the consensus check.
 */
export const deriveCommitMaterial = (
  candidate: PhaseAValidatedTx,
  nativeTx: MidgardNativeTxFull,
  rules: Parameters<typeof admissionRulesKey>[0],
): CommitMaterial => ({
  rootValue: encodeValidatedTransactionRootValue(nativeTx),
  candidate: encodeCheckedCandidate(candidate),
  phaseARulesKey: admissionRulesKey(rules),
  leaves: candidate.graph.produced.map((row) =>
    outputDescriptor({
      outRef: row[LedgerColumns.OUTREF],
      outputCbor: row[LedgerColumns.OUTPUT],
    }),
  ),
});

/**
 * `[u32 length][rootValue][u32 length][candidate][u32 length][phaseARulesKey]`,
 * then each leaf as `[u32 length][bytes]` to the end. Lengths are
 * little-endian.
 */
export const encodeCommitMaterial = (material: CommitMaterial): Buffer => {
  const parts = [
    material.rootValue,
    material.candidate,
    Buffer.from(material.phaseARulesKey),
    ...material.leaves,
  ];
  const out = Buffer.allocUnsafe(
    parts.reduce((size, part) => size + 4 + part.length, 0),
  );
  let at = 0;
  for (const part of parts) {
    out.writeUInt32LE(part.length, at);
    part.copy(out, at + 4);
    at += 4 + part.length;
  }
  return out;
};

/** The material `encodeCommitMaterial` wrote as `bytes`. */
export const decodeCommitMaterial = (bytes: Buffer): CommitMaterial => {
  const parts: Buffer[] = [];
  for (let at = 0; at < bytes.length; ) {
    const end = at + 4 + bytes.readUInt32LE(at);
    parts.push(bytes.subarray(at + 4, end));
    at = end;
  }
  const [rootValue, candidate, phaseARulesKey, ...leaves] = parts;
  return {
    rootValue: rootValue!,
    candidate: candidate!,
    phaseARulesKey: phaseARulesKey!.toString(),
    leaves,
  };
};

/** The Phase A candidate encoded material holds, of the transaction `tx`
 * (`decodeCheckedCandidate`); it reads no other part of the material. */
export const candidateOfEncodedMaterial = (
  bytes: Uint8Array,
  tx: Parameters<typeof decodeCheckedCandidate>[1],
): PhaseAValidatedTx => {
  const buffer = Buffer.from(bytes.buffer, bytes.byteOffset, bytes.byteLength);
  const at = 4 + buffer.readUInt32LE(0);
  return decodeCheckedCandidate(
    buffer.subarray(at + 4, at + 4 + buffer.readUInt32LE(at)),
    tx,
  );
};

export type AcceptedCommitMaterial = Pick<
  CommitMaterial,
  "rootValue" | "leaves"
> &
  AdmittedTxValidationCert;

type CachedMaterial = Omit<AcceptedCommitMaterial, "spentOutRefHexes"> & {
  readonly txFullHash: Buffer;
};

/** Only the Phase B acceptance path creates this record. Spent references
 * already travel in the same delta. The cache is local to this process. */
export const encodeAcceptedMaterial = (
  pending: { readonly material: Buffer; readonly txFullHash: Buffer },
  accepted: PhaseAValidatedTx,
  l1SlotConfig: Parameters<typeof admissionCertRulesKey>[1],
): Buffer => {
  const { rootValue, phaseARulesKey, leaves } = decodeCommitMaterial(
    pending.material,
  );
  const { validityIntervalStart, validityIntervalEnd, fee } = accepted.ledgerTx;
  return serialize({
    rootValue,
    leaves,
    txFullHash: pending.txFullHash,
    rulesKey: admissionCertRulesKey(phaseARulesKey, l1SlotConfig),
    validityIntervalStart,
    validityIntervalEnd,
    fee,
    referenceOutRefHexes: accepted.graph.referenceOutRefHexes,
  } satisfies CachedMaterial);
};

/** A body id does not bind its witnesses. Only reuse a certificate and
 * transaction leaf for the exact bytes that passed admission. */
export const decodeAcceptedMaterial = (
  bytes: Buffer,
  txCbor: Buffer,
  spent: readonly Buffer[],
): AcceptedCommitMaterial | undefined => {
  const cached = deserialize(bytes) as CachedMaterial;
  if (
    !cached.txFullHash.equals(
      computeMidgardNativeTxFullHashFromCanonicalCbor(txCbor),
    )
  )
    return undefined;
  return {
    ...cached,
    spentOutRefHexes: spent.map((ref) => ref.toString("hex")),
  };
};
