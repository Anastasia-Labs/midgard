import assert from "node:assert/strict";
import { spawnSync } from "node:child_process";
import {
  chmodSync,
  mkdirSync,
  mkdtempSync,
  rmSync,
  writeFileSync,
} from "node:fs";
import { createServer } from "node:net";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";
import { test } from "node:test";
import { fileURLToPath } from "node:url";

const SCRIPT = resolve(
  fileURLToPath(new URL(".", import.meta.url)),
  "start-test-postgres.sh",
);

/** A bin directory whose `pg_ctl` reports `version` and starts nothing. */
const fakeBin = (root, version) => {
  const bin = join(root, `pg-${version}`);
  mkdirSync(bin);
  const tools = {
    pg_ctl: `if [ "$1" = --version ]; then echo "pg_ctl (PostgreSQL) ${version}"; fi`,
    pg_isready: "exit 0",
  };
  for (const [name, body] of Object.entries(tools)) {
    writeFileSync(join(bin, name), `#!/usr/bin/env bash\n${body}\n`);
    chmodSync(join(bin, name), 0o755);
  }
  return bin;
};

/** A port nothing listens on, so the script takes its start path. */
const freePort = () =>
  new Promise((done) => {
    const server = createServer().listen(0, "127.0.0.1", () => {
      const { port } = server.address();
      server.close(() => done(port));
    });
  });

const start = async (t, { dataMajor, binVersion }) => {
  const root = mkdtempSync(join(tmpdir(), "midgard-test-pg-"));
  t.after(() => rmSync(root, { recursive: true, force: true }));
  const data = join(root, "data");
  mkdirSync(data);
  writeFileSync(join(data, "PG_VERSION"), `${dataMajor}\n`);
  return spawnSync("bash", [SCRIPT, "start"], {
    encoding: "utf8",
    env: {
      ...process.env,
      PGPORT: String(await freePort()),
      MIDGARD_TEST_PG_DATA: data,
      MIDGARD_PG_BIN: fakeBin(root, binVersion),
    },
  });
};

test("starts an existing data directory with binaries of its own major", async (t) => {
  const result = await start(t, { dataMajor: 17, binVersion: "17.2" });
  assert.equal(result.status, 0, result.stderr);
  assert.match(result.stdout, /^started: /u);
});

test("refuses binaries of another major and names both versions", async (t) => {
  const result = await start(t, { dataMajor: 17, binVersion: "15.20" });
  assert.equal(result.status, 1);
  assert.match(
    result.stderr,
    /initialised by PostgreSQL 17, but only PostgreSQL 15 binaries were found/u,
  );
  assert.equal(result.stdout, "");
});
