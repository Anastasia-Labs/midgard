/** A seal rechecks every final byte, even when the stream already offered it.
 * Send one copy of the fields over the private port so the worker can keep
 * its originals. Structured clone would reconstruct up to a million views. */
import type { DaEntry } from "@al-ft/midgard-core/da-blob";
import type { DaBlobClientBlock } from "@al-ft/midgard-da/blob-client";

export const packSealBlock = ({
  header,
  blockTimeMs,
  transactions,
  entries,
}: DaBlobClientBlock) => {
  const fields: Uint8Array[] = [];
  for (const { id, bytes } of transactions) fields.push(id, bytes);
  for (const entry of entries) {
    if (entry.kind !== "transaction") fields.push(entry.key, entry.value);
    if (entry.kind === "transaction" || entry.kind === "forcedTransaction")
      fields.push(entry.tx);
  }
  const ends = new Uint32Array(fields.length);
  let size = 0;
  for (const [index, field] of fields.entries()) {
    size += field.length;
    ends[index] = size;
  }
  const bytes = new Uint8Array(size);
  let at = 0;
  for (const field of fields) {
    bytes.set(field, at);
    at += field.length;
  }
  return {
    header,
    blockTimeMs,
    txCount: transactions.length,
    kinds: entries.map(({ kind }) => kind),
    ends,
    bytes,
  };
};

export type PackedSealBlock = ReturnType<typeof packSealBlock>;

export const unpackSealBlock = ({
  header,
  blockTimeMs,
  txCount,
  kinds,
  ends,
  bytes,
}: PackedSealBlock): DaBlobClientBlock => {
  let next = 0;
  let start = 0;
  const field = () => {
    const end = ends[next++]!;
    const value = bytes.subarray(start, end);
    start = end;
    return value;
  };
  const transactions = [];
  for (let i = 0; i < txCount; i++)
    transactions.push({ id: field(), bytes: field() });
  const entries = kinds.map((kind): DaEntry => {
    if (kind === "transaction") return { kind, tx: field() };
    const key = field();
    const value = field();
    return kind === "forcedTransaction"
      ? { kind, key, value, tx: field() }
      : { kind, key, value };
  });
  return { header, blockTimeMs, transactions, entries };
};
