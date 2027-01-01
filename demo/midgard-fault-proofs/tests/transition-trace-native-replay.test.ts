import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";

import { encodeCbor } from "@al-ft/midgard-core/codec/cbor";
import { describe, expect, it } from "vitest";

import { openNativeKvLedgerStore } from "../src/ledger-store/native-kv.js";
import { detectTransitionTraceFaults } from "../src/transition-trace/detect.js";
import { keyValuePhasProof } from "../src/transition-trace/phas.js";
import { reconstructDaPayload } from "../src/transition-trace/reconstruct.js";
import {
  deriveTransitionTraceReplayEvidence,
  matchingNormalTransitions,
} from "../src/transition-trace/replay.js";
import { memoryLedger } from "./support/fixture-ledger.js";
import { buildL2ReplayBlock } from "./transition-trace-challenger.build-l2-replay-fixture.js";
import {
  LEDGER_OUTPUT_CBOR,
  tag4OutputWithNonMinimalLovelace,
} from "./transition-trace-challenger.native-material.js";

describe("replica transition replay", () => {
  it.each([true, false])(
    "checks normal transaction roots and preserves the first fraud proof (matching=%s)",
    async (matchingCommittedRoot) => {
      const path = await mkdtemp(join(tmpdir(), "watcher-replay-"));
      const handle = openNativeKvLedgerStore({ path: join(path, "ledger") });
      try {
        // Keep trace boundaries valid while committing a different output.
        const replayedOutputCbor = Buffer.from(LEDGER_OUTPUT_CBOR, "hex");
        if (!matchingCommittedRoot)
          replayedOutputCbor[replayedOutputCbor.length - 2] = 1;
        const { block, predecessorEntries } = await buildL2ReplayBlock({
          matchingCommittedRoot: true,
          replayedOutputCbor,
          withBranchProof: true,
        });
        const current = await reconstructDaPayload({
          payloadEnvelopeCbor: block.payloadEnvelopeCbor,
          committedHeader: block.header,
          expectedHeaderHash: block.headerHash,
          scratch: handle.store.scratch,
        });
        const base = current.header.prevUtxosRoot;
        const memory = await memoryLedger(predecessorEntries, base);
        const native = await handle.store.admit(predecessorEntries, base);
        const evidence = (predecessor: typeof memory) =>
          deriveTransitionTraceReplayEvidence({
            current,
            predecessor,
            deposits: [],
            network: "Custom",
            depositPolicyId: "34".repeat(28),
          });
        const reference = await detectTransitionTraceFaults(
          current,
          await evidence(memory),
        );
        expect(await matchingNormalTransitions(current, memory)).toBe(false);
        const matches = await matchingNormalTransitions(current, native);
        expect(matches).toBe(matchingCommittedRoot);
        const found = matches
          ? []
          : await detectTransitionTraceFaults(current, await evidence(native));
        expect(found).toEqual(reference);
        if (!matchingCommittedRoot) {
          expect(found).toContainEqual(
            expect.objectContaining({
              kind: "invalidOneStepTransition",
              buildable: true,
            }),
          );
        }
        if (matches) {
          const entry = current.transactions[0]!;
          const outputsPreimage = encodeCbor([
            tag4OutputWithNonMinimalLovelace(),
          ]);
          expect(
            await matchingNormalTransitions(
              { ...current, transactions: [{ ...entry, outputsPreimage }] },
              native,
            ),
          ).toBe(false);
        }
        expect(
          await matchingNormalTransitions(
            { ...current, transactions: [] },
            native,
          ),
        ).toBe(false);
      } finally {
        await handle.close();
        await rm(path, { recursive: true, force: true });
      }
    },
  );

  it("reconstructs identical roots and checked lazy openings with the replica owner", async () => {
    const path = await mkdtemp(join(tmpdir(), "watcher-roots-"));
    const handle = openNativeKvLedgerStore({ path: join(path, "ledger") });
    try {
      const { block } = await buildL2ReplayBlock({
        matchingCommittedRoot: true,
      });
      const input = {
        payloadEnvelopeCbor: block.payloadEnvelopeCbor,
        committedHeader: block.header,
        expectedHeaderHash: block.headerHash,
      };
      const reference = await reconstructDaPayload(input);
      const scratch = handle.store.scratch!;
      expect(scratch).toBeDefined();
      const native = await reconstructDaPayload({ ...input, scratch });
      expect(native.rootData).toEqual(reference.rootData);
      const root = native.rootData.transactions;
      const entry = root.entries[0]!;
      const open = (tree: typeof root) =>
        keyValuePhasProof(
          { ...tree, root: tree.phasRoot },
          entry.key,
          entry.value,
        );
      expect(await open(root)).toEqual(
        await open(reference.rootData.transactions),
      );
      await expect(
        keyValuePhasProof(
          { ...root, root: root.phasRoot },
          entry.key,
          Buffer.alloc(0),
        ),
      ).rejects.toMatchObject({ code: "missingWitnessData" });
      await expect(
        open({ ...root, phasRoot: "aa".repeat(32) }),
      ).rejects.toMatchObject({ code: "proofConstructionFailed" });
      await expect(
        reconstructDaPayload({
          ...input,
          scratch: { ...scratch } as typeof scratch,
        }),
      ).rejects.toThrow();
      expect(await handle.storage.retainedRoots()).toEqual([]);
    } finally {
      await handle.close();
      await rm(path, { recursive: true, force: true });
    }
  });
});
