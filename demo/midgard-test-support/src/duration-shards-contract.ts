/**
 * The partition contract every package that shards by duration
 * (`durationShards` in `../duration-shards.js`) pins in its own suite: on
 * every shard count, each current test file runs in exactly one shard. The
 * planner's package-independent behavior is tested in `../tests/`.
 * A package calls {@link describeDurationShards} from one test file.
 */

import { readdirSync } from "node:fs";
import { join } from "node:path";

import { describe, expect, it } from "vitest";

import {
  planDurationShards,
  readShardDurationTable,
} from "../duration-shards.js";

type Entry = { readonly id: string; readonly file: string };

export const describeDurationShards = ({
  packageRoot,
  tablePath,
  ciShardCount,
  testFile = /\.test\.tsx?$/u,
}: {
  /** Absolute package directory, the Vitest root. */
  readonly packageRoot: string;
  /** The package's committed duration table. */
  readonly tablePath: string;
  /** The `--shard=i/<count>` count Node CI runs the package with. */
  readonly ciShardCount: number;
  /** Test files under `tests/`, as the package's Vitest include globs name them. */
  readonly testFile?: RegExp;
}): void => {
  const table = readShardDurationTable(tablePath);
  const testFiles = readdirSync(join(packageRoot, "tests"), {
    recursive: true,
    encoding: "utf8",
  })
    .filter((name) => testFile.test(name))
    .map((name) => `tests/${name.split("\\").join("/")}`)
    .sort();
  const shardsOf = (entries: readonly Entry[], count: number) => {
    const plan = planDurationShards({ entries, count, table });
    return Array.from({ length: count }, (_, index) =>
      entries
        .filter(({ id }) => plan.get(id) === index + 1)
        .map(({ id }) => id),
    );
  };
  const counts = Array.from({ length: ciShardCount + 3 }, (_, i) => i + 1);

  describe("duration-aware CI shards", () => {
    it("runs every current test file in exactly one shard, on every shard count", () => {
      expect(testFiles.length).toBeGreaterThan(0);
      const entries = testFiles.map((file) => ({ id: file, file }));
      for (const count of counts) {
        const shards = shardsOf(entries, count);
        expect(shards.flat().sort()).toEqual(testFiles);
        if (count <= ciShardCount)
          for (const shard of shards) expect(shard.length).toBeGreaterThan(0);
      }
    });
  });
};
