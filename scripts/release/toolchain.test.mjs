import assert from "node:assert/strict";
import { mkdirSync, mkdtempSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { dirname, resolve } from "node:path";
import { test } from "node:test";

import {
  ENROLLED,
  MANIFEST,
  tagPins,
  toolchainProblems,
} from "./toolchain.mjs";

const MANIFEST_VERSIONS = {
  node: "24.22.3",
  go: "1.26.5",
  rust: "1.91.0",
  postgres: "15",
  kupo: "2.11.0",
};
const DOCKERFILE = [
  "ARG MIDGARD_NODE_BUILD_IMAGE=node:24.22.3",
  "ARG MIDGARD_NODE_RUNTIME_IMAGE=node:24.22.3-bookworm-slim",
  "ARG MIDGARD_GO_BUILD_IMAGE=golang:1.26.5-bookworm",
  "ARG MIDGARD_RUST_BUILD_IMAGE=rust:1.91.0-bookworm",
  `RUN test "$(go version | awk '{print $3}')" = "go1.26.5"`,
].join("\n");
const COMPOSE = [
  "  db:",
  "    image: postgres:15.15-alpine@sha256:d4c3",
  "  kupo:",
  "    image: cardanosolutions/kupo:${KUPO_IMAGE_TAG:-v2.11.0@sha256:0a8c}",
].join("\n");

const tree = (t, files) => {
  const root = mkdtempSync(resolve(tmpdir(), "midgard-toolchain-"));
  t.after(() => rmSync(root, { recursive: true, force: true }));
  for (const [path, text] of Object.entries({
    [MANIFEST]: JSON.stringify(MANIFEST_VERSIONS),
    ...files,
  })) {
    mkdirSync(dirname(resolve(root, path)), { recursive: true });
    writeFileSync(resolve(root, path), text);
  }
  return root;
};
const enrolled = (paths) =>
  ENROLLED.filter((entry) => paths.includes(entry.path));
const SCENE = {
  "demo/mg-sequencer/Dockerfile": DOCKERFILE,
  "demo/mg-sequencer/docker-compose.yaml": COMPOSE,
};

test("a tag pins its version, a v-prefixed release or a variant of it", () => {
  assert.ok(tagPins("24.22.3", "24.22.3"));
  assert.ok(tagPins("v7.0.0", "7.0.0"));
  assert.ok(tagPins("24.22.3-bookworm-slim", "24.22.3"));
  assert.ok(tagPins("15.15-alpine", "15"));
  assert.ok(tagPins("2630.1-hotfix-3f6cb73", "2630.1-hotfix"));
  assert.ok(!tagPins("16-alpine", "15"));
  assert.ok(!tagPins("24.22.30", "24.22.3"));
  assert.ok(!tagPins("v24.22.2", "24.22.3"));
});

test("files that agree with the manifest have no problems", (t) => {
  const root = tree(t, SCENE);
  assert.deepEqual(toolchainProblems(root, enrolled(Object.keys(SCENE))), []);
});

test("a pin that differs from the manifest is named with its file", (t) => {
  const root = tree(t, {
    ...SCENE,
    "demo/mg-sequencer/Dockerfile": DOCKERFILE.replace(
      "golang:1.26.5-bookworm",
      "golang:1.26.4-bookworm",
    ),
    "demo/mg-sequencer/docker-compose.yaml": COMPOSE.replace(
      "postgres:15.15",
      "postgres:16.4",
    ),
  });
  assert.deepEqual(toolchainProblems(root, enrolled(Object.keys(SCENE))), [
    "demo/mg-sequencer/Dockerfile: golang:1.26.4-bookworm differs from go 1.26.5",
    "demo/mg-sequencer/docker-compose.yaml: postgres:16.4-alpine differs from postgres 15",
  ]);
});

test("a guard on the running Node's major is held to the manifest's major", (t) => {
  const guard = "demo/midgard-node-tools/src/devnet-stack/build.ts";
  const problems = (text) =>
    toolchainProblems(
      tree(t, { ...SCENE, [guard]: text }),
      enrolled([...Object.keys(SCENE), guard]),
    );
  assert.deepEqual(problems("if (major !== 24) throw new Error();"), []);
  assert.deepEqual(problems("if (major !== 22) throw new Error();"), [
    `${guard}: major !== 22 differs from node 24.22.3`,
  ]);
  assert.deepEqual(problems("// no guard"), [
    `${guard}: no node version pin found`,
  ]);
});

test("a compose default tag is read through its variable", (t) => {
  const root = tree(t, {
    ...SCENE,
    "demo/mg-sequencer/docker-compose.yaml": COMPOSE.replace(
      "v2.11.0",
      "v2.10.0",
    ),
  });
  assert.deepEqual(toolchainProblems(root, enrolled(Object.keys(SCENE))), [
    "demo/mg-sequencer/docker-compose.yaml: kupo:v2.10.0 differs from kupo 2.11.0",
  ]);
});

test("a file that stops pinning one of its tools fails, even if another file still pins it", (t) => {
  const root = tree(t, {
    ...SCENE,
    "demo/mg-sequencer/docker-compose.dev.yaml": COMPOSE,
    "demo/mg-sequencer/docker-compose.yaml": COMPOSE.replace(
      "postgres:15.15-alpine@sha256:d4c3",
      "postgres@sha256:d4c3",
    ),
  });
  assert.deepEqual(
    toolchainProblems(
      root,
      enrolled([
        ...Object.keys(SCENE),
        "demo/mg-sequencer/docker-compose.dev.yaml",
      ]),
    ),
    ["demo/mg-sequencer/docker-compose.yaml: no postgres version pin found"],
  );
});

test("a manifest tool no enrolled file pins fails", (t) => {
  const root = tree(t, {
    ...SCENE,
    "demo/mg-sequencer/docker-compose.yaml": COMPOSE.replace(
      "kupo:${KUPO_IMAGE_TAG:-v2.11.0@sha256:0a8c}",
      "kupo:latest",
    ),
  });
  assert.deepEqual(toolchainProblems(root, enrolled(Object.keys(SCENE))), [
    `${MANIFEST}: kupo is pinned by no enrolled file`,
  ]);
});

test("an .env.example image default is read by its variable name", (t) => {
  const root = tree(t, {
    [MANIFEST]: JSON.stringify({
      "cardano-node": "11.1.0",
      ogmios: "7.0.0",
      kupo: "2.11.0",
      "mithril-client": "2630.1-hotfix",
    }),
    "demo/mg-sequencer/.env.example": [
      "CARDANO_NODE_IMAGE_TAG=11.1.0",
      "OGMIOS_IMAGE_TAG=v7.0.0@sha256:8892",
      "KUPO_IMAGE_TAG=v2.10.0@sha256:0a8c",
      "MITHRIL_CLIENT_IMAGE_TAG=2630.1-hotfix-3f6cb73@sha256:e512",
    ].join("\n"),
  });
  assert.deepEqual(
    toolchainProblems(root, enrolled(["demo/mg-sequencer/.env.example"])),
    [
      "demo/mg-sequencer/.env.example: KUPO_IMAGE_TAG=v2.10.0 differs from kupo 2.11.0",
    ],
  );
});
