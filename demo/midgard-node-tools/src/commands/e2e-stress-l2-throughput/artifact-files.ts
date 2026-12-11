import { createReadStream, createWriteStream } from "node:fs";
import { appendFile } from "node:fs/promises";
import { default as readline } from "node:readline";

import {
  type OpenLoopCorpusRow,
  type OpenLoopSubmitRecord,
  parseOpenLoopCorpusLine,
} from "../stress-open-loop.js";
import { type E2EL2StressSummary } from "./types.js";

export const appendEvent = async (
  eventsNdjsonPath: string,
  event: Readonly<Record<string, unknown>>,
): Promise<void> => {
  await appendFile(eventsNdjsonPath, `${JSON.stringify(event)}\n`, "utf8");
};

export async function* readNdjsonLines(path: string): AsyncGenerator<string> {
  const reader = readline.createInterface({
    input: createReadStream(path, { encoding: "utf8" }),
    crlfDelay: Infinity,
  });
  for await (const line of reader) {
    const trimmed = line.trim();
    if (trimmed.length > 0) {
      yield trimmed;
    }
  }
}

export const readJsonFile = async (path: string): Promise<unknown> => {
  const chunks: string[] = [];
  for await (const chunk of createReadStream(path, { encoding: "utf8" })) {
    chunks.push(chunk);
  }
  return JSON.parse(chunks.join("")) as unknown;
};

export const readSubmitRecords = async (
  path: string,
): Promise<readonly OpenLoopSubmitRecord[]> => {
  const records: OpenLoopSubmitRecord[] = [];
  let index = 0;
  for await (const line of readNdjsonLines(path)) {
    index += 1;
    const parsed = JSON.parse(line) as Partial<OpenLoopSubmitRecord>;
    if (
      typeof parsed.txHash !== "string" ||
      typeof parsed.scheduledAtMs !== "number" ||
      typeof parsed.submittedAtMs !== "number" ||
      typeof parsed.scheduleSlipMs !== "number" ||
      typeof parsed.latencyMs !== "number" ||
      !("statusCode" in parsed) ||
      !("error" in parsed)
    ) {
      throw new Error(`submit-records row ${index.toString()} is invalid`);
    }
    records.push({
      txHash: parsed.txHash.toLowerCase(),
      scheduledAtMs: parsed.scheduledAtMs,
      submittedAtMs: parsed.submittedAtMs,
      scheduleSlipMs: parsed.scheduleSlipMs,
      latencyMs: parsed.latencyMs,
      statusCode:
        typeof parsed.statusCode === "number" ? parsed.statusCode : null,
      responseTxId:
        typeof parsed.responseTxId === "string" ? parsed.responseTxId : null,
      error: typeof parsed.error === "string" ? parsed.error : null,
    });
  }
  return records;
};

export const readCorpusRowsForRecords = async ({
  corpusPath,
  records,
}: {
  readonly corpusPath: string;
  readonly records: readonly OpenLoopSubmitRecord[];
}): Promise<ReadonlyMap<string, OpenLoopCorpusRow>> => {
  const needed = new Set(records.map((record) => record.txHash.toLowerCase()));
  const found = new Map<string, OpenLoopCorpusRow>();
  if (needed.size === 0) {
    return found;
  }
  let index = 0;
  for await (const line of readNdjsonLines(corpusPath)) {
    index += 1;
    const row = parseOpenLoopCorpusLine(line, index);
    if (needed.has(row.txHash)) {
      found.set(row.txHash, row);
      if (found.size === needed.size) {
        break;
      }
    }
  }
  const missing = [...needed].filter((txHash) => !found.has(txHash));
  if (missing.length > 0) {
    throw new Error(
      `corpus lookup missed ${missing.length.toString()} submitted tx hashes`,
    );
  }
  return found;
};

const writeChunk = (
  stream: ReturnType<typeof createWriteStream>,
  chunk: string,
): Promise<void> =>
  stream.write(chunk, "utf8")
    ? Promise.resolve()
    : new Promise((resolve, reject) => {
        const onDrain = () => {
          stream.off("error", onError);
          resolve();
        };
        const onError = (error: Error) => {
          stream.off("drain", onDrain);
          reject(error);
        };
        stream.once("drain", onDrain);
        stream.once("error", onError);
      });

const writeJsonArray = async (
  stream: ReturnType<typeof createWriteStream>,
  items: readonly unknown[],
): Promise<void> => {
  await writeChunk(stream, "[");
  for (let index = 0; index < items.length; index += 1) {
    const prefix = index === 0 ? "\n" : ",\n";
    await writeChunk(stream, `${prefix}${JSON.stringify(items[index])}`);
  }
  await writeChunk(stream, items.length === 0 ? "]" : "\n]");
};

/**
 * Streams `summary.json` directly to disk so sustained 5k TPS runs (150k+ rows
 * carrying `canonicalCborHex`) never assemble a single >512 MiB V8 string while
 * preserving the exact `midgard-e2e-l2-stress-summary-v1` JSON schema.
 */
export const writeStressSummaryJson = async (
  path: string,
  summary: E2EL2StressSummary,
): Promise<void> => {
  const stream = createWriteStream(path, { encoding: "utf8", flags: "w" });
  const { openLoop, transactions, ...rest } = summary;
  try {
    await writeChunk(stream, "{");
    let first = true;
    for (const [key, value] of Object.entries(rest)) {
      if (value === undefined) continue;
      const prefix = first ? "\n" : ",\n";
      first = false;
      await writeChunk(
        stream,
        `${prefix}${JSON.stringify(key)}: ${JSON.stringify(value, null, 2)}`,
      );
    }
    if (openLoop !== undefined) {
      const { corpus, ...openLoopRest } = openLoop;
      const { rows, ...corpusRest } = corpus;
      await writeChunk(stream, `${first ? "\n" : ",\n"}"openLoop": {`);
      first = false;
      let firstOpenLoop = true;
      for (const [key, value] of Object.entries(openLoopRest)) {
        if (value === undefined) continue;
        await writeChunk(
          stream,
          `${firstOpenLoop ? "\n" : ",\n"}${JSON.stringify(key)}: ${JSON.stringify(value, null, 2)}`,
        );
        firstOpenLoop = false;
      }
      await writeChunk(stream, `${firstOpenLoop ? "\n" : ",\n"}"corpus": {`);
      let firstCorpus = true;
      for (const [key, value] of Object.entries(corpusRest)) {
        if (value === undefined) continue;
        await writeChunk(
          stream,
          `${firstCorpus ? "\n" : ",\n"}${JSON.stringify(key)}: ${JSON.stringify(value, null, 2)}`,
        );
        firstCorpus = false;
      }
      await writeChunk(stream, `${firstCorpus ? "\n" : ",\n"}"rows": `);
      await writeJsonArray(stream, rows);
      await writeChunk(stream, "\n}\n}");
    }
    await writeChunk(stream, `${first ? "\n" : ",\n"}"transactions": `);
    await writeJsonArray(stream, transactions);
    await writeChunk(stream, "\n}\n");
    await new Promise<void>((resolve, reject) => {
      stream.once("error", reject);
      stream.end(resolve);
    });
  } catch (error) {
    stream.destroy();
    throw error;
  }
};

export const translateEngineEvents = async ({
  engineEventsNdjson,
  eventsNdjsonPath,
  now,
}: {
  readonly engineEventsNdjson: string;
  readonly eventsNdjsonPath: string;
  readonly now: () => Date;
}): Promise<void> => {
  let translatedStageIndex = 0;
  for await (const line of readNdjsonLines(engineEventsNdjson)) {
    const event = JSON.parse(line) as {
      readonly event?: string;
      readonly at?: string;
      readonly [key: string]: unknown;
    };
    if (event.event === "stage_started") {
      await appendEvent(eventsNdjsonPath, {
        event: "stress.observer.started",
        at: event.at ?? now().toISOString(),
        stageName: event.name,
        targetRateTps: event.targetRateTps,
      });
    } else if (event.event === "counter_sample") {
      await appendEvent(eventsNdjsonPath, {
        event: "stress.aggregate_observer.sample",
        at: event.at ?? now().toISOString(),
        source: "canonical_engine",
        counters: event.counters,
        phase: event.phase,
      });
    } else if (event.event === "stage_finished") {
      translatedStageIndex += 1;
      await appendEvent(eventsNdjsonPath, {
        event:
          translatedStageIndex === 1
            ? "stress_submission_finished"
            : "stress.observer.finished",
        at: event.at ?? now().toISOString(),
        stageName: event.name,
        submitted: event.submitted,
        submitErrors: event.submitErrors,
        abortedCorpusExhausted: event.aborted_corpus_exhausted,
      });
    }
  }
};

const MAX_STDOUT_STRESS_TRANSACTIONS = 1_000;

/**
 * Keeps CLI stdout bounded on sustained runs (e.g. 150k txs) while full
 * transaction and corpus rows remain streamed to `summary.json`.
 */
export const compactSummaryForStdout = (
  summary: E2EL2StressSummary,
): unknown => {
  if (summary.transactions.length <= MAX_STDOUT_STRESS_TRANSACTIONS) {
    return summary;
  }
  const { openLoop, transactions, ...rest } = summary;
  return {
    ...rest,
    ...(openLoop === undefined
      ? {}
      : {
          openLoop: {
            ...openLoop,
            corpus: {
              requiredTransactionCount:
                openLoop.corpus.requiredTransactionCount,
              selectedTransactionCount:
                openLoop.corpus.selectedTransactionCount,
              corpusShape: openLoop.corpus.corpusShape,
              corpusSliceId: openLoop.corpus.corpusSliceId,
              rowsOmittedFromStdoutCount: openLoop.corpus.rows.length,
            },
          },
        }),
    transactionsOmittedFromStdoutCount: transactions.length,
  };
};
