import assert from "node:assert/strict";
import { resolve } from "node:path";
import { fileURLToPath } from "node:url";
import test from "node:test";

import { artifactChannels, channelIdentity } from "./artifacts.mjs";
import { compact, main, parse } from "../contrib.mjs";
import { fixture } from "./fixture.test-support.mjs";
import { devnetPlan, withPorts } from "./operations.mjs";

const root = fileURLToPath(new URL("../..", import.meta.url));
test("argument parsing rejects ambiguous shell-like options and keeps file selectors structured", () => {
  assert.deepEqual(
    parse([
      "test",
      "--package",
      "example",
      "--file",
      "tests/a.test.ts",
      "--file",
      "tests/b.test.ts",
    ]).files,
    ["tests/a.test.ts", "tests/b.test.ts"],
  );
  assert.throws(() => parse(["--plan", "--execute"]), /exclusive/u);
  assert.throws(() => parse(["--shell", "rm -rf"]), /unknown/u);
  assert.deepEqual(
    compact({ inputs: { sha256: "abc", files: { "a.ts": "xyz" } } }),
    { inputs: { sha256: "abc", fileCount: 1 } },
  );
});

test("a --root that is not an existing checkout is a usage error, not a stack trace", async (t) => {
  const errors = [];
  t.mock.method(console, "error", (text) => errors.push(text));
  const missing = resolve(
    fileURLToPath(new URL(".", import.meta.url)),
    "no-such-checkout",
  );
  assert.equal(
    await main(["worktree", "create", "--branch", "x", "--root", missing]),
    2,
  );
  assert.match(
    errors.join("\n"),
    /--root .*no-such-checkout is not an existing checkout/u,
  );
});

test("artifact identities follow the existing registry", () => {
  const channels = artifactChannels(root).channels;
  assert.ok(channelIdentity(root, channels[0]).sha256);
});

test("two same-checkout devnet runs receive deterministic separate identities and port bounds", async (t) => {
  const scratch = fixture(t);
  const first = devnetPlan(scratch, "first");
  assert.deepEqual(first, devnetPlan(scratch, "first"));
  assert.notDeepEqual(first.env, devnetPlan(scratch, "second").env);
  await assert.rejects(
    withPorts([5433], () => assert.fail("shared test port acquired")),
    /excluding/u,
  );
  await assert.rejects(
    withPorts([21000, 21000], () => assert.fail("duplicate port acquired")),
    /distinct/u,
  );
});
