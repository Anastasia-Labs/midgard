import { execFile } from "node:child_process";
import { constants } from "node:fs";
import { access, readFile } from "node:fs/promises";
import { isAbsolute, resolve } from "node:path";
import { promisify } from "node:util";

import {
  DEPLOYMENT_PROFILES,
  isProductionDeploymentProfileName,
  SELECTED_DEPLOYMENT_PROFILE,
} from "@al-ft/midgard-core/deployment-profile";
import { parse } from "dotenv";

import { isCelestiaStack } from "./celestia.js";
import {
  checkStackEnvironment,
  stackIntentDigest,
  watcherKeyFileEnvs,
} from "./preflight.js";
import {
  parsePublicStackInputs,
  type PublicStackInputs,
} from "./public-inputs.js";
import { checkPublicInputs } from "./public-node.js";

export type StackCommitteeDaConfig = {
  readonly scheme?: "committee-v1";
  ports: {
    database: number;
    committeeApiBase: number;
    committeeTransportBase: number;
    retainedTransport: number;
  };
  members: { seedEnv: string; transportEnv: string }[];
  producerTransportEnv: string;
  retainedTransportEnv: string;
  submitterSeedEnv: string;
  databasePasswordEnv: string;
  readerPasswordEnv: string;
  /**
   * Further producers the committee admits, such as a second operator's
   * node: each by the public multiaddr it listens on, ending in
   * `/p2p/<peer id>`, never by its key.
   */
  admittedProducers?: string[];
};

export type StackCelestiaDaConfig = {
  readonly scheme: "celestia-v1";
};

export type StackDaConfig = StackCommitteeDaConfig | StackCelestiaDaConfig;

type StackConfigBase = {
  nodeRoot: string;
  envFile: string;
  runDirectory: string;
  endpoint: string;
  /** Optional `mg-node` HTTP read endpoint (/utxos, /tx-status, /deposit-status). Defaults to `endpoint`. */
  readEndpoint?: string;
  timeoutMs: number;
  wallets: Record<string, { seedEnv: string; minimumLovelace: string }>;
  watcher: {
    processTemplate: string;
    releaseDirectory: string;
    releaseInput: string | null;
    configDirectory: string;
    composeEnvFile: string;
  };
  journey: {
    depositLovelace: string;
    transferLovelace: string;
    cycles: number;
  };
  /** A production profile's public node inputs; absent for preprod-testing. */
  public?: PublicStackInputs;
  /** The running stack a second instance attaches to (attached-config.ts). */
  attachedTo?: StackConfig;
};

export type CommitteeStackConfig = StackConfigBase & {
  da: StackCommitteeDaConfig;
};

export type CelestiaStackConfig = StackConfigBase & {
  da: StackCelestiaDaConfig;
};

export type StackConfig = CommitteeStackConfig | CelestiaStackConfig;

/** Host ports reserved by a stack's DA services (empty under `celestia-v1`). */
export const stackDaPorts = (config: StackConfig): number[] =>
  isCelestiaStack(config)
    ? []
    : [
        config.da.ports.database,
        config.da.ports.retainedTransport,
        ...config.da.members.flatMap((_, index) => [
          config.da.ports.committeeApiBase + index,
          config.da.ports.committeeTransportBase + index,
        ]),
      ];

function record(value: unknown, label: string): Record<string, unknown> {
  if (!value || typeof value !== "object" || Array.isArray(value))
    throw new Error(`${label} must be an object`);
  return value as Record<string, unknown>;
}
function exact(value: unknown, keys: readonly string[], label: string) {
  const result = record(value, label);
  if (Object.keys(result).sort().join() !== [...keys].sort().join())
    throw new Error(`${label} has missing or unknown fields`);
  return result;
}
function text(value: unknown, label: string): string {
  if (typeof value !== "string" || !value.trim())
    throw new Error(`${label} must be a nonempty string`);
  return value;
}
function positive(value: unknown, label: string): number {
  if (typeof value !== "number" || !Number.isSafeInteger(value) || value <= 0)
    throw new Error(`${label} must be a positive integer`);
  return value;
}
function amount(value: unknown, label: string) {
  const result = text(value, label);
  if (!/^[1-9][0-9]*$/.test(result))
    throw new Error(`${label} must be positive lovelace`);
  return result;
}
function envName(value: unknown): string {
  const name = text(value, "environment variable");
  if (!/^[A-Z][A-Z0-9_]*$/.test(name))
    throw new Error("Invalid environment variable name");
  return name;
}
export function localUrl(
  value: string,
  protocols: readonly string[] = ["http:", "ws:"],
): string {
  const url = new URL(value);
  if (
    !protocols.includes(url.protocol) ||
    !["127.0.0.1", "localhost", "[::1]"].includes(url.hostname) ||
    url.username ||
    url.password
  )
    throw new Error(
      "The full-stack command requires a local provider/operations URL",
    );
  return value.replace(/\/$/, "");
}
export function parseStackConfig(value: unknown): StackConfig {
  const fields = [
    "nodeRoot",
    "envFile",
    "runDirectory",
    "endpoint",
    "timeoutMs",
    "wallets",
    "da",
    "watcher",
    "journey",
  ];
  // Only a production-profile stack has `public`; `readEndpoint` is optional everywhere.
  const rawRecord = record(value, "stack configuration");
  const expectedFields = [
    ...fields,
    ...(["readEndpoint", "public"] as const).filter((k) =>
      Object.prototype.hasOwnProperty.call(rawRecord, k),
    ),
  ];
  const input = exact(value, expectedFields, "stack configuration");
  const path = (key: string) => {
    const result = text(input[key], key);
    if (!isAbsolute(result)) throw new Error(`${key} must be absolute`);
    return resolve(result);
  };
  const wallets = Object.fromEntries(
    Object.entries(record(input.wallets, "wallets")).map(([role, raw]) => {
      const wallet = exact(
        raw,
        ["seedEnv", "minimumLovelace"],
        `wallet ${role}`,
      );
      return [
        role,
        {
          seedEnv: envName(wallet.seedEnv),
          minimumLovelace: amount(wallet.minimumLovelace, role),
        },
      ];
    }),
  );
  const daRaw = record(input.da, "DA configuration");
  const hasScheme = Object.prototype.hasOwnProperty.call(daRaw, "scheme");
  const scheme = hasScheme ? daRaw.scheme : "committee-v1";
  if (scheme !== "committee-v1" && scheme !== "celestia-v1")
    throw new Error(
      `DA scheme must be "committee-v1" or "celestia-v1", got ${JSON.stringify(scheme)}`,
    );
  const celestia = scheme === "celestia-v1";
  const baseWalletRoles = [
    "operator",
    "merge",
    "reference",
    "settlement",
    "user",
    "recipient",
    "prover",
  ] as const;
  const committeeOnlyRoles = [
    "daSubmitter",
    "availability",
    "daResponder",
  ] as const;
  const requiredRoles = celestia
    ? baseWalletRoles
    : [...baseWalletRoles, ...committeeOnlyRoles];
  for (const role of requiredRoles)
    if (!wallets[role]) throw new Error(`Missing ${role} wallet budget`);
  if (celestia)
    for (const role of committeeOnlyRoles)
      if (wallets[role])
        throw new Error(
          `Wallet ${role} belongs only to committee-v1 stacks; remove it for celestia-v1`,
        );
  for (const [role, seedEnv] of Object.entries({
    operator: "L1_OPERATOR_SEED_PHRASE",
    merge: "L1_OPERATOR_SEED_PHRASE_FOR_MERGE_TX",
    reference: "L1_REFERENCE_SCRIPT_SEED_PHRASE",
    settlement: "L1_SETTLEMENT_SEED_PHRASE",
  }))
    if (wallets[role]!.seedEnv !== seedEnv)
      throw new Error(`Wallet ${role} must use ${seedEnv}`);

  let parsedDa: StackDaConfig;
  if (celestia) {
    exact(input.da, ["scheme"], "DA configuration");
    parsedDa = { scheme: "celestia-v1" };
  } else {
    const daFields = [
      ...(hasScheme ? ["scheme"] : []),
      "ports",
      "members",
      "producerTransportEnv",
      "retainedTransportEnv",
      "submitterSeedEnv",
      "databasePasswordEnv",
      "readerPasswordEnv",
      ...(Object.prototype.hasOwnProperty.call(daRaw, "admittedProducers")
        ? ["admittedProducers"]
        : []),
    ];
    const da = exact(input.da, daFields, "DA configuration");
    let admittedProducers: string[] | undefined;
    if (da.admittedProducers !== undefined) {
      if (!Array.isArray(da.admittedProducers))
        throw new Error("DA admittedProducers must be a list");
      admittedProducers = da.admittedProducers.map((value: unknown) =>
        text(value, "DA admitted producer"),
      );
    }
    if (
      !Array.isArray(da.members) ||
      da.members.length === 0 ||
      da.members.length > 256
    )
      throw new Error("Configure between one and 256 DA members");
    const members = da.members.map((raw) => {
      const member = exact(raw, ["seedEnv", "transportEnv"], "DA member");
      return {
        seedEnv: envName(member.seedEnv),
        transportEnv: envName(member.transportEnv),
      };
    });
    const rawPorts = exact(
      da.ports,
      [
        "database",
        "committeeApiBase",
        "committeeTransportBase",
        "retainedTransport",
      ],
      "DA ports",
    );
    const ports = Object.fromEntries(
      Object.entries(rawPorts).map(([name, raw]) => [
        name,
        positive(raw, `DA port ${name}`),
      ]),
    ) as StackCommitteeDaConfig["ports"];
    const usedPorts = [
      ports.database,
      ports.retainedTransport,
      ...members.flatMap((_, index) => [
        ports.committeeApiBase + index,
        ports.committeeTransportBase + index,
      ]),
    ];
    if (
      usedPorts.some((port) => port > 65535) ||
      new Set(usedPorts).size !== usedPorts.length
    )
      throw new Error("DA ports must be distinct TCP ports");
    parsedDa = {
      ...(hasScheme ? { scheme: "committee-v1" as const } : {}),
      ports,
      members,
      producerTransportEnv: envName(da.producerTransportEnv),
      retainedTransportEnv: envName(da.retainedTransportEnv),
      submitterSeedEnv: envName(da.submitterSeedEnv),
      databasePasswordEnv: envName(da.databasePasswordEnv),
      readerPasswordEnv: envName(da.readerPasswordEnv),
      ...(admittedProducers === undefined ? {} : { admittedProducers }),
    };
  }
  const watcher = exact(
    input.watcher,
    [
      "processTemplate",
      "releaseDirectory",
      "releaseInput",
      "configDirectory",
      "composeEnvFile",
    ],
    "watcher configuration",
  );
  for (const value of Object.values(watcher).filter((value) => value !== null))
    if (!isAbsolute(text(value, "watcher path")))
      throw new Error("Watcher paths must be absolute");
  const journey = exact(
    input.journey,
    ["depositLovelace", "transferLovelace", "cycles"],
    "journey",
  );
  const depositLovelace = amount(journey.depositLovelace, "deposit");
  const transferLovelace = amount(journey.transferLovelace, "transfer");
  if (BigInt(depositLovelace) <= BigInt(transferLovelace) + 2_000_000n)
    throw new Error("Deposit must cover the transfer, change and L2 fee");
  const base: StackConfigBase = {
    nodeRoot: path("nodeRoot"),
    envFile: path("envFile"),
    runDirectory: path("runDirectory"),
    // A production-profile node serves HTTPS on the loopback port as well.
    endpoint: localUrl(text(input.endpoint, "endpoint"), [
      "http:",
      "ws:",
      "https:",
    ]),
    ...(input.readEndpoint === undefined
      ? {}
      : {
          readEndpoint: localUrl(text(input.readEndpoint, "readEndpoint"), [
            "http:",
            "https:",
          ]),
        }),
    timeoutMs: positive(input.timeoutMs, "timeoutMs"),
    wallets,
    watcher: watcher as StackConfig["watcher"],
    journey: {
      depositLovelace,
      transferLovelace,
      cycles: positive(journey.cycles, "cycles"),
    },
    ...(input.public === undefined
      ? {}
      : { public: parsePublicStackInputs(input.public, { celestia }) }),
  };
  return parsedDa.scheme === "celestia-v1"
    ? { ...base, da: parsedDa }
    : { ...base, da: parsedDa };
}

/**
 * Production profiles (Preprod public/rehearsal and Mainnet), which run the
 * public route: a release image over HTTPS with a signed release and the
 * compiled operator allow-list.
 */
const PUBLIC_STACK_PROFILES = Object.values(DEPLOYMENT_PROFILES)
  .filter(
    (profile) =>
      (profile.network === "Preprod" || profile.network === "Mainnet") &&
      isProductionDeploymentProfileName(profile.name),
  )
  .map((profile) => profile.name as string);
/** The deployment profiles the stack deploys, each compiled by its own build. */
const STACK_PROFILES = ["preprod-testing", ...PUBLIC_STACK_PROFILES];

export async function loadStackConfig(path: string) {
  const config = parseStackConfig(JSON.parse(await readFile(path, "utf8")));
  const env = parse(await readFile(config.envFile));
  const derived = await promisify(execFile)(
    "bash",
    [
      "scripts/operator-compose.sh",
      "--print-env",
      "--env-file",
      config.envFile,
    ],
    {
      cwd: config.nodeRoot,
      env: { ...env, PATH: process.env.PATH, HOME: process.env.HOME },
    },
  );
  Object.assign(env, parse(derived.stdout));
  if (
    Number(new URL(config.endpoint).port || 80) !==
    Number(env.MIDGARD_NODE_API_HOST_PORT ?? env.PORT ?? 3000)
  )
    throw new Error("Node endpoint does not match Compose host port");
  const profileName = env.MIDGARD_DEPLOYMENT_PROFILE ?? "";
  const profileDef = Object.values(DEPLOYMENT_PROFILES).find(
    (candidate) => candidate.name === profileName,
  );
  if (
    profileDef === undefined ||
    !STACK_PROFILES.includes(profileName) ||
    env.NETWORK !== profileDef.network
  )
    throw new Error(
      `Require a supported profile (${STACK_PROFILES.join(", ")}) with matching NETWORK`,
    );
  // The node, deploy and journey commands run the profile this checkout compiled.
  const compiled: string = SELECTED_DEPLOYMENT_PROFILE.name;
  if (compiled !== env.MIDGARD_DEPLOYMENT_PROFILE)
    throw new Error(
      `This checkout is compiled for ${compiled}, but ${config.envFile} sets MIDGARD_DEPLOYMENT_PROFILE=${env.MIDGARD_DEPLOYMENT_PROFILE}; build that profile first: node demo/scripts/deployment-profiles.mjs generate ${env.MIDGARD_DEPLOYMENT_PROFILE} && pnpm --dir demo/midgard-node-tools run build`,
    );
  // A public node needs every public input before anything is built or spent.
  if (PUBLIC_STACK_PROFILES.includes(compiled))
    await checkPublicInputs(config, env);
  else if (config.public !== undefined)
    throw new Error(
      `The public section belongs only to a public stack (${PUBLIC_STACK_PROFILES.join(" or ")}); remove it for ${compiled}`,
    );
  else if (new URL(config.endpoint).protocol === "https:")
    throw new Error(
      "A preprod-testing node serves plain HTTP; use an http:// endpoint",
    );
  for (const key of ["MIN_FEE_A", "MIN_FEE_B"])
    if (!/^[0-9]+$/.test(env[key] ?? ""))
      throw new Error(`Set exact ${key} in the node environment`);
  for (const wallet of Object.values(config.wallets))
    if (!env[wallet.seedEnv]) throw new Error(`Missing ${wallet.seedEnv}`);
  if (!isCelestiaStack(config)) {
    for (const key of [
      config.da.producerTransportEnv,
      config.da.retainedTransportEnv,
      config.da.submitterSeedEnv,
      config.da.databasePasswordEnv,
      config.da.readerPasswordEnv,
      ...config.da.members.flatMap((member) => [
        member.seedEnv,
        member.transportEnv,
      ]),
    ])
      if (!env[key]) throw new Error(`Missing ${key}`);
    if (env[config.da.databasePasswordEnv] === env[config.da.readerPasswordEnv])
      throw new Error("DA reader and writer passwords must differ");
    if (config.da.submitterSeedEnv !== config.wallets.daSubmitter!.seedEnv)
      throw new Error("DA submitter wallet budget does not match its signer");
    for (const key of [
      config.da.producerTransportEnv,
      config.da.retainedTransportEnv,
      ...config.da.members.map((member) => member.transportEnv),
    ])
      if (env[key]!.startsWith("file:"))
        throw new Error(
          "Use persistent seed/hex transport identities; container file sources are not portable",
        );
  }
  if (
    BigInt(config.wallets.user!.minimumLovelace) <
    BigInt(config.journey.depositLovelace) * BigInt(config.journey.cycles) +
      10_000_000n
  )
    throw new Error("User funding budget must cover all deposits and fees");
  const watcherSecrets = parse(await readFile(config.watcher.composeEnvFile));
  for (const key of watcherKeyFileEnvs(config)) {
    const path = watcherSecrets[key];
    if (!path || !isAbsolute(path))
      throw new Error(`Set absolute ${key} in watcher Compose environment`);
    await access(path, constants.R_OK);
  }
  if (config.watcher.releaseInput) {
    const release = JSON.parse(
      await readFile(config.watcher.releaseInput, "utf8"),
    ) as { signingKeyFile?: string; programCommitments?: unknown };
    if (!release.signingKeyFile || !isAbsolute(release.signingKeyFile))
      throw new Error("Release input needs an absolute signingKeyFile");
    record(release.programCommitments, "Release program commitments");
  }
  await checkStackEnvironment(config, env);
  return { config, env, intentDigest: await stackIntentDigest(config, env) };
}
