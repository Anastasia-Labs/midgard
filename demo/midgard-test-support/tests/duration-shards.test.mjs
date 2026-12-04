import assert from "node:assert/strict";
import { mkdtempSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { test } from "node:test";

import {
  durationShardSequencer,
  planDurationShards,
  readShardDurationTable,
} from "../duration-shards.js";

/** Forty files the table knows, with costs three orders of magnitude apart,
 * and a table written to a temporary directory. */
const fixture = (t) => {
  const directory = mkdtempSync(join(tmpdir(), "midgard-shards-test-"));
  t.after(() => rmSync(directory, { recursive: true, force: true }));
  const known = Array.from(
    { length: 40 },
    (_, index) => `tests/known-${index}.test.ts`,
  );
  const tablePath = join(directory, "ci-file-durations.json");
  writeFileSync(
    tablePath,
    JSON.stringify({
      forksPerShard: 2,
      reservedSeconds: {},
      defaultSeconds: 5,
      files: Object.fromEntries(
        known.map((file, index) => [file, ((index * 37) % 400) + 1]),
      ),
    }),
  );
  return { known, tablePath, table: readShardDurationTable(tablePath) };
};

const counts = [1, 2, 3, 4, 6, 9, 12];

test("places files the table does not know, and ignores input order", (t) => {
  const { known, table } = fixture(t);
  const entries = [
    ...known,
    ...Array.from({ length: 25 }, (_, index) => `tests/new-${index}.test.ts`),
  ].map((file) => ({ id: file, file }));
  const shardsOf = (list, count) => {
    const plan = planDurationShards({ entries: list, count, table });
    return Array.from({ length: count }, (_, index) =>
      list
        .filter(({ id }) => plan.get(id) === index + 1)
        .map(({ id }) => id)
        .sort(),
    );
  };
  for (const count of counts) {
    const forward = shardsOf(entries, count);
    assert.deepEqual(shardsOf([...entries].reverse(), count), forward);
    assert.deepEqual(forward.flat().sort(), entries.map(({ id }) => id).sort());
  }
});

test("shards Vitest specifications through the sequencer, longest first", async (t) => {
  const { known, tablePath, table } = fixture(t);
  const Sequencer = durationShardSequencer({ tablePath });
  const root = "/package";
  const specs = known.map((file, index) => ({
    moduleId: `${root}/${file}`,
    project: { name: index % 7 === 0 ? "interactive" : "testing" },
  }));
  for (const count of counts) {
    const seen = [];
    for (let index = 1; index <= count; index++) {
      const sequencer = new Sequencer({
        config: { root, shard: { index, count } },
      });
      const mine = await sequencer.sort(await sequencer.shard(specs));
      const seconds = mine.map(
        ({ moduleId }) =>
          table.files.get(moduleId.slice(root.length + 1)) ??
          table.defaultSeconds,
      );
      assert.deepEqual(
        seconds,
        [...seconds].sort((a, b) => b - a),
      );
      seen.push(...mine.map(({ moduleId }) => moduleId));
    }
    assert.deepEqual(seen.sort(), specs.map(({ moduleId }) => moduleId).sort());
  }
});
