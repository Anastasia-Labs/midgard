import { existsSync } from "node:fs";
import { Worker } from "node:worker_threads";

import { acceptsOutput, type OrdinaryOutput } from "./ordinary-output-check.js";

const verifyPage = async (
  entry: URL,
  outputs: readonly OrdinaryOutput[],
): Promise<boolean> => {
  if (!outputs.length) return true;
  const worker = new Worker(entry, { workerData: outputs, execArgv: [] });
  return await new Promise<boolean>((resolve) => {
    let complete = false;
    worker.once("message", (count: unknown) => {
      complete = count === outputs.length;
    });
    worker.once("error", () => {
      complete = false;
    });
    // A message before a crash is not a successful scan.
    worker.once("exit", (code) => resolve(code === 0 && complete));
  });
};

/** Prove the output grammar once per distinct (index, bytes), including
 * the descriptor and ledger proof grammar for every resolved input. */
export const verifyOrdinaryOutputs = async (
  spent: ReadonlySet<string>,
  outputs: ReadonlyMap<string, Buffer>,
): Promise<boolean> => {
  const seen = new Map<string, OrdinaryOutput>();
  let retained = 0;
  for (const [key, bytes] of outputs) {
    // Canonical fixed out-refs end with the two-byte output index.
    const outputIndex = Number.parseInt(key.slice(-4), 16);
    const id = outputIndex.toString() + ":" + bytes.toString("hex");
    const item = seen.get(id);
    if (item) {
      if (spent.has(key)) item.resolved = true;
      continue;
    }
    // Bound both the number of cloned objects and the bytes sent to workers.
    retained += bytes.length;
    if (retained > 64 * 1024 * 1024 || seen.size >= 300_000) return false;
    const row = {
      outputIndex,
      bytes,
      resolved: spent.has(key),
    };
    seen.set(id, row);
  }
  // Cold worker startup dominates on short blocks and workloads with many
  // identical outputs. Bound inline work by both item count and total size.
  if (seen.size <= 256 && retained <= 64 * 1024)
    return [...seen.values()].every(acceptsOutput);

  // tsup emits shared chunks in dist/ and the worker in dist/workflow/.
  // Source-based tests also run that exact compiled worker.
  const entry = [
    new URL("./workflow/ordinary-proof-worker.js", import.meta.url),
    new URL("../../dist/workflow/ordinary-proof-worker.js", import.meta.url),
  ].find((path) => existsSync(path));
  if (!entry) return false;

  const pages: OrdinaryOutput[][] = [[], []];
  let i = 0;
  for (const row of seen.values()) {
    // Copy slices out of larger backing stores before structured cloning.
    pages[i++ % pages.length]!.push({
      ...row,
      bytes: Uint8Array.from(row.bytes),
    });
  }
  const results = await Promise.allSettled(
    pages.map((page) => verifyPage(entry, page)),
  );
  return results.every((r) => r.status === "fulfilled" && r.value);
};
