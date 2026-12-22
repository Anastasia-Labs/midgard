import assert from "node:assert/strict";
import { createHash } from "node:crypto";
import {
  mkdirSync,
  mkdtempSync,
  readFileSync,
  rmSync,
  writeFileSync,
} from "node:fs";
import { tmpdir } from "node:os";
import { dirname, resolve } from "node:path";
import { fileURLToPath } from "node:url";
import { test } from "node:test";

import { profileDigest } from "../../demo/scripts/deployment-profiles.mjs";
import { blueprintSourceHash } from "../../demo/scripts/lib/blueprint-stamp.mjs";
import { verifyPublicImageInputs } from "./check-image-inputs.mjs";

const source = resolve(dirname(fileURLToPath(import.meta.url)), "../..");
const revision = "ab".repeat(20);
const profile = "preprod-public";
const sha256 = (bytes) => createHash("sha256").update(bytes).digest("hex");
const fixture = () => {
  const root = mkdtempSync(resolve(tmpdir(), "midgard-public-image-inputs-"));
  const write = (name, value) => {
    const path = resolve(root, name);
    mkdirSync(dirname(path), { recursive: true });
    writeFileSync(
      path,
      typeof value === "string" ? value : JSON.stringify(value),
    );
  };
  for (const directory of ["lib", "validators", "env"])
    write(`onchain/aiken/${directory}/test.ak`, "// isolated verifier control");
  write("onchain/aiken/aiken.lock", "locked");
  write("onchain/aiken/aiken.toml", "project");
  write("demo/flake.lock", JSON.stringify({ version: 7 }));
  write("demo/pnpm-lock.yaml", "locked");
  const profiles = {
    [profile]: {
      name: profile,
      network: "Preprod",
      da_transport: { retention_days: 120 },
    },
  };
  write(
    "demo/midgard-core/src/generated-deployment-profiles.ts",
    // The generator formats the module, which leaves property names unquoted.
    `export const DEPLOYMENT_PROFILES = ${JSON.stringify(profiles).replace(/"([a-z_]+)":/gu, "$1:")} as const;\nexport const SELECTED_DEPLOYMENT_PROFILE = DEPLOYMENT_PROFILES["${profile}"];\n`,
  );
  const blueprint = {
    validators: [{ title: "known.spend.spend", compiledCode: "00" }],
  };
  write("onchain/aiken/plutus.json", blueprint);
  const stamp = {
    profile: profiles[profile],
    profileDigest: profileDigest(profiles[profile]),
    blueprintHash: sha256(JSON.stringify(blueprint)),
    sourceHash: blueprintSourceHash(root),
  };
  write("onchain/aiken/plutus.json.deployment.json", stamp);
  return {
    root,
    write,
    stamp,
    blueprint,
    remove: () => rmSync(root, { recursive: true, force: true }),
  };
};
const withFixture = async (run) => {
  const value = fixture();
  try {
    await run(value);
  } finally {
    value.remove();
  }
};

test("binds the selected public module, blueprint and frozen source inputs", () =>
  withFixture(async ({ root, stamp }) => {
    const result = await verifyPublicImageInputs({ root, revision, profile });
    assert.equal(result.sourceRevision, revision);
    assert.equal(result.deploymentProfileDigest, stamp.profileDigest);
    assert.equal(result.blueprintHash, stamp.blueprintHash);
    assert.match(result.pnpmLockHash, /^[0-9a-f]{64}$/u);
  }));
test("refuses moving revision and a testing-profile selection", () =>
  withFixture(async ({ root }) => {
    for (const args of [
      { root, revision: "main", profile },
      { root, revision, profile: "preprod-testing" },
    ])
      await assert.rejects(
        () => verifyPublicImageInputs(args),
        /full source revision/,
      );
  }));
test("refuses changed blueprint bytes, source and profile object", async () => {
  for (const mutate of [
    ({ write }) =>
      write("onchain/aiken/plutus.json", {
        validators: [{ title: "known.spend.spend", compiledCode: "01" }],
      }),
    ({ write }) => write("onchain/aiken/lib/test.ak", "// different source"),
    ({ write, stamp }) =>
      write("onchain/aiken/plutus.json.deployment.json", {
        ...stamp,
        profile: { ...stamp.profile, network: "Mainnet" },
      }),
  ])
    await withFixture(async (value) => {
      mutate(value);
      await assert.rejects(
        () => verifyPublicImageInputs({ root: value.root, revision, profile }),
        /differs from frozen source/,
      );
    });
});
test("refuses a testing core module beside a public blueprint", () =>
  withFixture(async ({ root, write }) => {
    write(
      "demo/midgard-core/src/generated-deployment-profiles.ts",
      'export const DEPLOYMENT_PROFILES = {};\nexport const SELECTED_DEPLOYMENT_PROFILE = { name: "preprod-testing" };',
    );
    await assert.rejects(
      () => verifyPublicImageInputs({ root, revision, profile }),
      /does not select/,
    );
  }));
test("refuses a stale public profile object in the actual generated module", () =>
  withFixture(async ({ root, write }) => {
    write(
      "demo/midgard-core/src/generated-deployment-profiles.ts",
      'export const DEPLOYMENT_PROFILES = {"preprod-public":{"name":"preprod-public"}} as const;\nexport const SELECTED_DEPLOYMENT_PROFILE = DEPLOYMENT_PROFILES["preprod-public"];',
    );
    await assert.rejects(
      () => verifyPublicImageInputs({ root, revision, profile }),
      /generated profile differs/,
    );
  }));
test("refuses zero, duplicate and malformed validator censuses", async () => {
  for (const validators of [
    [],
    [{ title: "duplicate" }, { title: "duplicate" }],
    [{ title: 1 }],
    [{ title: "" }],
  ])
    await withFixture(async ({ root, write }) => {
      write("onchain/aiken/plutus.json", { validators });
      await assert.rejects(
        () => verifyPublicImageInputs({ root, revision, profile }),
        /complete unique validator census/,
      );
    });
});

const services = [
  "mg-sequencer",
  "mg-challenger",
  "da-committee-node",
  "mg-node",
];
test("a build that names no target gives the public image", () => {
  for (const service of services) {
    const dockerfile = readFileSync(
      resolve(source, `demo/${service}/Dockerfile`),
      "utf8",
    );
    const stages = [...dockerfile.matchAll(/^FROM \S+(?: AS (\S+))?$/gmu)].map(
      ([, name]) => name,
    );
    assert.equal(stages.at(-1), "public-final", service);
    // Without their build contexts these stages run, and refuse.
    for (const context of ["release-source", "onchain"])
      assert.match(
        dockerfile,
        new RegExp(` AS ${context}\nRUN echo "[^"]+" >&2; exit 1\n`, "u"),
        `${service} ${context}`,
      );
  }
});

test("every public-build Dockerfile copies the files its input check reads and installs root workspace deps", () => {
  for (const service of services) {
    const dockerfile = readFileSync(
      resolve(source, `demo/${service}/Dockerfile`),
      "utf8",
    );
    assert.match(dockerfile, /FROM build AS public-build/u, service);
    assert.match(dockerfile, /AS public-final/u, service);
    for (const file of ["flake.lock", "toolchain.json"])
      assert.ok(
        dockerfile.includes(
          `COPY --from=release-source /demo/${file} /workspace/demo/${file}\n`,
        ),
        `${service} ${file}`,
      );
    assert.match(
      dockerfile,
      /pnpm install --frozen-lockfile --filter \. --filter /u,
      service,
    );
  }
});
