import assert from "node:assert/strict";
import { mkdirSync, readFileSync, writeFileSync } from "node:fs";
import { resolve } from "node:path";
import test from "node:test";

import { atomicJson } from "./files.mjs";
import { fixture } from "./fixture.test-support.mjs";
import { acceptancePlan, generateDevnet } from "./operations.mjs";
import { verifyReceipt } from "./receipts.mjs";

test("devnet generation keeps each run id's assets in a durable directory under the home and verifies them", async (t) => {
  const root = fixture(t);
  const home = resolve(root, "home");
  const path = "demo/example/package.json";
  const pkg = JSON.parse(readFileSync(resolve(root, path)));
  pkg.name = "midgard-node-tools";
  atomicJson(resolve(root, path), pkg);
  const script = resolve(
    root,
    "demo/midgard-node-tools/devnet/isolated-chain/scripts/generate.sh",
  );
  mkdirSync(resolve(script, ".."), { recursive: true });
  // Exercise the generator's required environment and output contract without
  // launching a Cardano container or claiming live chain acceptance.
  writeFileSync(
    script,
    '#!/bin/sh\nset -eu\n: "${MIDGARD_ISOLATED_CHAIN_RUN_DIR:?MIDGARD_ISOLATED_CHAIN_RUN_DIR is required}"\ntest ! -e "$MIDGARD_ISOLATED_CHAIN_RUN_DIR"\nmkdir "$MIDGARD_ISOLATED_CHAIN_RUN_DIR"\nprintf config > "$MIDGARD_ISOLATED_CHAIN_RUN_DIR/config.json"\n',
  );
  // The run id fixes the allocation's ports, which another process on this
  // machine may hold; the generator refuses those, so try another run id.
  let runId;
  let receipt;
  for (let attempt = 0; receipt === undefined; attempt++) {
    runId = `directory-check-${attempt.toString()}`;
    try {
      receipt = await generateDevnet(root, runId, {
        env: {
          ...process.env,
          HOME: home,
          MIDGARD_ISOLATED_CHAIN_RUN_DIR: root,
        },
      });
    } catch (error) {
      if (attempt >= 20 || !/is unavailable: EADDRINUSE/u.test(error.message))
        throw error;
    }
  }
  assert.equal(receipt.status, "passed", receipt.reason);
  const directory = receipt.allocation.env.MIDGARD_ISOLATED_CHAIN_RUN_DIR;
  assert.notEqual(
    directory,
    root,
    "ambient run directories must not select an existing deployment",
  );
  assert.ok(
    directory.startsWith(`${resolve(home, ".midgard-devnet")}/`),
    `${directory} is not under the durable devnet root`,
  );
  assert.ok(directory.endsWith(`-${runId}`));
  assert.equal(
    readFileSync(resolve(directory, "config.json"), "utf8"),
    "config",
  );
  assert.equal(verifyReceipt(root, receipt.path).status, "passed");
  await assert.rejects(
    generateDevnet(root, runId, { env: { ...process.env, HOME: home } }),
    /already exists; choose another --run-id/u,
  );
  writeFileSync(resolve(directory, "config.json"), "tampered");
  assert.throws(
    () => verifyReceipt(root, receipt.path),
    /retained generator artifact changed/u,
  );
});

test("acceptancePlan admits celestia-v1 stack configs without committee ports", (t) => {
  const root = fixture(t);
  const nodeRoot = resolve(root, "demo/mg-sequencer");
  mkdirSync(nodeRoot, { recursive: true });
  const configPath = resolve(root, "celestia-stack.json");
  atomicJson(configPath, {
    nodeRoot,
    runDirectory: resolve(root, "run"),
    da: { scheme: "celestia-v1" },
  });
  const plan = acceptancePlan(root, configPath);
  assert.deepEqual(plan.ports, []);
  assert.equal(plan.runDirectory, resolve(root, "run"));
});
