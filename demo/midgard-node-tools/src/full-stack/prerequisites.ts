import { createHash } from "node:crypto";
import { readFile } from "node:fs/promises";
import { join, resolve } from "node:path";

import { parse } from "dotenv";

import { isCelestiaStack } from "./celestia.js";
import {
  configureHostNativeLedger,
  nativeLedgerPaths,
  shareWithContainers,
} from "./native-ledger.js";
import type { StackProcesses } from "./process.js";

/** `compose ps --format json` prints one JSON object per line only from Compose 2.21. */
export function assertComposeVersion(report: unknown) {
  const version = (report as { version?: unknown } | null)?.version;
  const match =
    typeof version === "string" ? /^v?(\d+)\.(\d+)\./.exec(version) : null;
  const [major, minor] = match ? [Number(match[1]), Number(match[2])] : [0, 0];
  if (major < 2 || (major === 2 && minor < 21))
    throw new Error(
      `Docker Compose 2.21 or newer is required; found ${String(version)}`,
    );
}

/**
 * Builds what the stack's host commands and images run: the contracts, the
 * packages, the node transport and the native owner. Points host commands at
 * the stack's Cardano node.
 */
async function buildStackPrograms(processes: StackProcesses) {
  const workspace = resolve(processes.config.nodeRoot, "..");
  assertComposeVersion(
    await processes.command(
      "compose-version",
      "docker",
      ["compose", "version", "--format", "json"],
      {},
      workspace,
      "host",
    ),
  );
  // Every package below compiles the profile the stack environment names.
  const profile = processes.env.MIDGARD_DEPLOYMENT_PROFILE!;
  await processes.command(
    "contracts-build",
    "pnpm",
    ["deployment:build", profile],
    {},
    workspace,
    "host",
  );
  for (const name of [
    "@al-ft/lucid-midgard",
    "@al-ft/l1-node-transport",
    "@al-ft/midgard-core",
    "@al-ft/midgard-da",
    "@al-ft/midgard-mpf-native",
    "@al-ft/midgard-sdk",
    "@al-ft/midgard-validation",
    "@al-ft/midgard-fault-proofs",
    // The node's L1 follower, and the origin scan of the deployment steps.
    "@al-ft/midgard-l1-follower",
    "@al-ft/midgard-replica",
    "mg-sequencer",
    "mg-challenger",
    // The user's own deposit and withdrawal tool the journey runs.
    "@al-ft/midgard-user-cli",
  ])
    await processes.command(
      `build-${name.replaceAll("/", "-")}`,
      "pnpm",
      ["--filter", name, "build"],
      {},
      workspace,
      "host",
    );
  await processes.command(
    "native-l1-node-transport-build",
    "pnpm",
    ["--filter", "@al-ft/l1-node-transport", "native:build"],
    { CGO_ENABLED: "0", GOTOOLCHAIN: "go1.26.5" },
    workspace,
    "host",
  );
  // The node and DA containers mount this binary and run it as their own users.
  await shareWithContainers(nativeLedgerPaths(processes).binary, true);
  await processes.command(
    "native-owner-build",
    "pnpm",
    ["--filter", "@al-ft/midgard-mpf-native", "native:build"],
    {},
    workspace,
    "host",
  );
  const owner = join(
    processes.config.nodeRoot,
    "../midgard-mpf-native/native/target/release/architecture-g-owner",
  );
  processes.env.MPF_NATIVE_OWNER_BINARY_PATH = owner;
  processes.env.MPF_NATIVE_OWNER_BINARY_SHA256 = createHash("sha256")
    .update(await readFile(owner))
    .digest("hex");
  configureHostNativeLedger(processes);
  return profile;
}

export async function prepareStackPrerequisites(processes: StackProcesses) {
  // loadStackConfig ran every offline check; these need the fresh builds.
  const watcherEnv = parse(
    await readFile(processes.config.watcher.composeEnvFile),
  );
  const profile = await buildStackPrograms(processes);
  // Every Compose command of a preprod-public stack names its role images.
  if (processes.config.public !== undefined) {
    const { preparePublicImages } = await import("./public-runtime.js");
    await preparePublicImages(processes);
  }
  await processes.compose("base-compose-check", ["config", "--quiet"]);
  const { checkFreshReleaseInput } = await import("./release.js");
  const { loadWatcherSecretText, decodeWatcherAuthenticationKey32 } =
    await import("mg-challenger");
  decodeWatcherAuthenticationKey32(
    await loadWatcherSecretText({
      kind: "file",
      path: watcherEnv.WATCHER_ROLLBACK_KEY_FILE!,
    }),
  );
  const { walletFromSeed } = await import("@lucid-evolution/lucid");
  const watcherWalletPairs = isCelestiaStack(processes.config)
    ? [["prover", "WATCHER_PROVER_KEY_FILE"]]
    : [
        ["prover", "WATCHER_PROVER_KEY_FILE"],
        ["availability", "WATCHER_AVAILABILITY_KEY_FILE"],
      ];
  for (const [role, key] of watcherWalletPairs) {
    const actual = await loadWatcherSecretText({
      kind: "file",
      path: watcherEnv[key!]!,
    });
    const expected = processes.env[processes.config.wallets[role!]!.seedEnv]!;
    if (
      walletFromSeed(actual, {
        network: "Preprod",
        addressType: "Enterprise",
      }).address !==
      walletFromSeed(expected, {
        network: "Preprod",
        addressType: "Enterprise",
      }).address
    )
      throw new Error(`Watcher ${role} secret differs from its funded wallet`);
  }
  await checkFreshReleaseInput(processes);
  return { profile, inputsChecked: true };
}

/**
 * A second instance builds its own node and reads the stack's Cardano node;
 * on a public stack it pulls the stack's release images instead.
 */
export async function prepareAttachedPrerequisites(processes: StackProcesses) {
  const profile = await buildStackPrograms(processes);
  if (processes.config.public !== undefined) {
    const { preparePublicImages } = await import("./public-runtime.js");
    await preparePublicImages(processes);
  }
  await processes.compose("base-compose-check", ["config", "--quiet"]);
  return { profile, inputsChecked: true };
}
