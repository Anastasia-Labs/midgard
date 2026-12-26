import assert from "node:assert/strict";
import { spawnSync } from "node:child_process";
import {
  copyFileSync,
  mkdirSync,
  mkdtempSync,
  readFileSync,
  rmSync,
} from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import test from "node:test";

import {
  goldenChannelEmitter,
  vectorsJson,
} from "../../midgard-core/scripts/golden-channel.mjs";

const isolatedGoldenConsumer = (t) => {
  const directory = mkdtempSync(join(tmpdir(), "midgard-golden-consumer-"));
  t.after(() => rmSync(directory, { recursive: true, force: true }));
  const core = join(directory, "node_modules/@al-ft/midgard-core");
  mkdirSync(join(core, "scripts"), { recursive: true });
  for (const file of ["package.json", "scripts/golden-channel.mjs"]) {
    copyFileSync(
      new URL(`../../midgard-core/${file}`, import.meta.url),
      join(core, file),
    );
  }
  return directory;
};

test("the public golden-channel import works without repository-only helpers", (t) => {
  const directory = isolatedGoldenConsumer(t);
  const result = spawnSync(
    process.execPath,
    [
      "--input-type=module",
      "-e",
      `import assert from "node:assert/strict";
       import { hex, bytes } from "@al-ft/midgard-core/scripts/golden-channel.mjs";
       assert.equal(hex(bytes("00abcdef")), "00abcdef");`,
    ],
    { cwd: directory, encoding: "utf8" },
  );
  assert.equal(result.status, 0, result.stderr);
});

test("goldenChannelEmitter writes and checks JSON vector fixtures", (t) => {
  const directory = mkdtempSync(join(tmpdir(), "midgard-golden-emitter-"));
  t.after(() => rmSync(directory, { recursive: true, force: true }));
  const target = join(directory, "vectors.json");
  const expected = vectorsJson({ version: 1, vectors: [{ id: "a" }] });
  goldenChannelEmitter({ repositoryRoot: directory, checkOnly: false })(
    target,
    expected,
  );
  assert.equal(readFileSync(target, "utf8"), expected);
  goldenChannelEmitter({ repositoryRoot: directory, checkOnly: true })(
    target,
    expected,
  );
  assert.throws(
    () =>
      goldenChannelEmitter({ repositoryRoot: directory, checkOnly: true })(
        target,
        `${expected}\n`,
      ),
    /stale generated artifact/u,
  );
});
