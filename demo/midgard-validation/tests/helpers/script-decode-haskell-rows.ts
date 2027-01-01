import { readFileSync } from "node:fs";

import { scriptDecodeStepScripts } from "../fixtures/script-decode-step-v1.vectors.mjs";

type HaskellRow = {
  readonly label: string;
  readonly flipBit?: number;
  readonly record: { readonly k: string; readonly phase2Class?: number };
};

const { rows } = JSON.parse(
  readFileSync(
    new URL(
      "../fixtures/script-decode-haskell-v1.vectors.json",
      import.meta.url,
    ),
    "utf8",
  ),
) as { readonly rows: readonly HaskellRow[] };
const corpus = new Map(
  scriptDecodeStepScripts()
    .filter(([, language]) => language === 3)
    .map(([label, , bytes]) => [label, bytes] as const),
);
export const scriptOf = (row: HaskellRow): Buffer => {
  const bytes = Buffer.from(corpus.get(row.label)!);
  if (row.flipBit !== undefined)
    bytes[row.flipBit >> 3]! ^= 0x80 >> (row.flipBit & 7);
  return bytes;
};
// A program whose version or scope fails it before evaluation has no run.
export const runnableRows = rows.filter(
  (row) => row.record.k === "decoded" && row.record.phase2Class === 0,
);
