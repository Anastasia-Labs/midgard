import { createHash } from "node:crypto";
import * as FS from "node:fs";
import { readFile } from "node:fs/promises";
import { resolve } from "node:path";

import { Effect } from "effect";

import { trimmedEnvironmentValue } from "../environment.js";
import { type MpfReplayCorpusBlock } from "../mpf/index.js";
import {
  assertSeededAdversarialCoverage,
  inspectAdversarialCoverage,
  replayArchitectureGOne,
} from "./mpf-replay.replay-architecture-gone.js";
import {
  assertEqual,
  DEFAULT_NATIVE_OWNER_BINARY_PATH,
  IMPLEMENTATIONS,
  type MpfReplayOptions,
  type MpfReplaySummary,
  type ReplayRoots,
  replayTypeScriptReference,
  SCRATCH_BUILDS,
} from "./mpf-replay.replay-type-script-reference.js";

export const replayMpfCorpusBlocks = (
  blocks: readonly MpfReplayCorpusBlock[],
  corpusPath: string,
  nativeOwner: MpfReplaySummary["nativeOwner"],
): Effect.Effect<MpfReplaySummary, unknown> =>
  Effect.gen(function* () {
    let runs = 0;
    let proofChecks = 0;
    const runsByImplementation = {
      typescript_reference: 0,
      architecture_g: 0,
    };
    const adversarialCoverage = {
      emptyEvents: 0,
      deleteReinsertEvents: 0,
      collapseResplitSequences: 0,
      longestHashedPrefixNibbles: 0,
    };
    for (const block of blocks) {
      if (block.version !== 1) {
        throw new Error(
          `Unsupported MPF corpus version: ${String(block.version)}`,
        );
      }
      const blockCoverage = inspectAdversarialCoverage(block);
      assertSeededAdversarialCoverage(block, blockCoverage);
      adversarialCoverage.emptyEvents += blockCoverage.emptyEvents;
      adversarialCoverage.deleteReinsertEvents +=
        blockCoverage.deleteReinsertEvents;
      adversarialCoverage.collapseResplitSequences +=
        blockCoverage.collapseResplitSequences;
      adversarialCoverage.longestHashedPrefixNibbles = Math.max(
        adversarialCoverage.longestHashedPrefixNibbles,
        blockCoverage.longestHashedPrefixNibbles,
      );
      let baseline: ReplayRoots | undefined;
      for (const scratchBuild of SCRATCH_BUILDS) {
        const result = yield* replayTypeScriptReference(block, scratchBuild);
        baseline ??= result.roots;
        assertEqual(
          `${block.label}:typescript_reference:${scratchBuild}`,
          baseline,
          result.roots,
        );
        assertEqual(`${block.label}:recorded`, block.expected, result.roots);
        runs += 1;
        runsByImplementation.typescript_reference += 1;
        proofChecks += result.proofChecks;
      }
      for (const scratchBuild of SCRATCH_BUILDS) {
        const result = yield* replayArchitectureGOne(
          block,
          scratchBuild,
          nativeOwner,
        );
        assertEqual(
          `${block.label}:architecture_g:${scratchBuild}`,
          baseline,
          result.roots,
        );
        assertEqual(`${block.label}:recorded`, block.expected, result.roots);
        runs += 1;
        runsByImplementation.architecture_g += 1;
        proofChecks += result.proofChecks;
      }
    }
    return {
      corpusPath,
      blocks: blocks.length,
      runs,
      proofChecks,
      implementations: IMPLEMENTATIONS,
      runsByImplementation,
      scratchBuilds: SCRATCH_BUILDS,
      nativeOwner,
      adversarialCoverage,
    };
  });

export const mpfReplayProgram = (
  corpusPath: string,
  options: MpfReplayOptions = {},
): Effect.Effect<MpfReplaySummary, unknown> =>
  Effect.gen(function* () {
    const binaryPath = resolve(
      options.nativeOwnerBinaryPath ??
        trimmedEnvironmentValue("MPF_NATIVE_OWNER_BINARY_PATH") ??
        DEFAULT_NATIVE_OWNER_BINARY_PATH,
    );
    const binarySha256 = yield* Effect.tryPromise({
      try: async () =>
        createHash("sha256")
          .update(await readFile(binaryPath))
          .digest("hex"),
      catch: (cause) =>
        new Error(`Failed to identify Architecture G owner ${binaryPath}`, {
          cause,
        }),
    });
    const text = yield* Effect.try({
      try: () => FS.readFileSync(corpusPath, "utf8"),
      catch: (cause) =>
        new Error(`Failed to read MPF corpus ${corpusPath}`, { cause }),
    });
    const blocks = text
      .split(/\r?\n/u)
      .map((line) => line.trim())
      .filter((line) => line.length > 0)
      .map((line) => JSON.parse(line) as MpfReplayCorpusBlock);
    return yield* replayMpfCorpusBlocks(blocks, corpusPath, {
      binaryPath,
      binarySha256,
    });
  });
