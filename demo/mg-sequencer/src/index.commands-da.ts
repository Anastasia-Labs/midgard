import { normalizeHex } from "@al-ft/midgard-core/hex";
import { Command } from "commander";

import * as AvailabilityChallengeCommand from "./commands/availability-challenge.js";
import { runAvailabilityJournalHolds } from "./commands/availability-journal.js";
import {
  collectStringOption,
  failCli,
  parseE2EEnvInheritanceOption,
  parseNonNegativeIntegerOption,
  parsePositiveIntegerOption,
  parseStringListOption,
  provideDatabaseServices,
  runCliEffect,
  tapJson,
  writeJson,
} from "./commands/cli-runtime.js";
import { type DaLibp2pPreflightMode } from "./da/libp2p-producer.js";
import { runDaLibp2pPreflightFromEnv } from "./da/libp2p-producer.probe-da-envelope-capabilities.js";
import {
  DA_LIBP2P_RUNTIME_PROFILES,
  type DaLibp2pRuntimeManifestOptions,
  type DaLibp2pRuntimeManifestTarget,
  generateDaLibp2pRuntimeManifest,
  writeDaLibp2pRuntimeManifest,
} from "./da/libp2p-runtime-manifest.js";
import { buildE2EProcessEnv, parseEnvOverrides } from "./e2e/env.js";
import { backfillMissingDaPayloadsFromAppliedJournals } from "./workers/commit-block-header/da-payload-backfill.js";

const parseOptionalHeaderHashOption = (value: unknown): string | undefined => {
  if (value === undefined) {
    return undefined;
  }
  if (typeof value !== "string") {
    throw new Error("--header-hash must be 28 bytes of hex");
  }
  return normalizeHex(value, { byteLength: 28, trim: false });
};

const parseDaLibp2pPreflightMode = (value: unknown): DaLibp2pPreflightMode => {
  if (value === "bind-listen" || value === "dial-only") {
    return value;
  }
  throw new Error("--mode must be bind-listen or dial-only");
};

const DA_LIBP2P_RUNTIME_TARGETS = new Set(["producer", "committee"]);

const parseDaLibp2pRuntimeTarget = (
  value: unknown,
): DaLibp2pRuntimeManifestTarget => {
  if (typeof value === "string" && DA_LIBP2P_RUNTIME_TARGETS.has(value)) {
    return value as DaLibp2pRuntimeManifestTarget;
  }
  throw new Error("--target must be producer or committee");
};

const parseDaLibp2pRuntimeProfile = (
  value: unknown,
): DaLibp2pRuntimeManifestOptions["profile"] => {
  if (
    typeof value === "string" &&
    (DA_LIBP2P_RUNTIME_PROFILES as readonly string[]).includes(value)
  ) {
    return value as DaLibp2pRuntimeManifestOptions["profile"];
  }
  throw new Error(
    `--profile must be one of ${DA_LIBP2P_RUNTIME_PROFILES.join(", ")}`,
  );
};

const parseDaLibp2pCommitteeMember = (
  value: string,
): DaLibp2pRuntimeManifestOptions["committeeMembers"][number] => {
  const [signerIndexRaw, daVkey, keySource, rolesRaw, endpointRaw, ...extra] =
    value.split(",");
  if (
    signerIndexRaw === undefined ||
    daVkey === undefined ||
    keySource === undefined ||
    rolesRaw === undefined ||
    extra.length > 0
  ) {
    throw new Error(
      "--committee-member must use signerIndex,daVkey,libp2pKeySource,role+role[,[host:]port]",
    );
  }
  const roles = rolesRaw
    .split("+")
    .map((role) => role.trim())
    .filter((role) => role.length > 0);
  if (roles.length === 0) {
    throw new Error("--committee-member roles must be non-empty");
  }
  return {
    signerIndex: parseNonNegativeIntegerOption(
      signerIndexRaw,
      "--committee-member signerIndex",
    ),
    daVkey,
    libp2pPrivateKeySource: keySource,
    roles,
    ...(endpointRaw === undefined
      ? {}
      : { endpoint: parseDaLibp2pCommitteeMemberEndpoint(endpointRaw) }),
  };
};

const parseDaLibp2pCommitteeMemberEndpoint = (
  value: string,
): { readonly host?: string; readonly port: number } => {
  const separator = value.lastIndexOf(":");
  const host = separator === -1 ? undefined : value.slice(0, separator);
  if (host !== undefined && host.length === 0) {
    throw new Error("--committee-member endpoint host must be non-empty");
  }
  const port = parsePositiveIntegerOption(
    value.slice(separator + 1),
    "--committee-member endpoint port",
  );
  return host === undefined ? { port } : { host, port };
};

const parseDaLibp2pCommitteeMembers = (
  values: unknown,
): DaLibp2pRuntimeManifestOptions["committeeMembers"] =>
  parseStringListOption(values, "--committee-member").map((value) =>
    parseDaLibp2pCommitteeMember(value),
  );

/** Data availability: libp2p manifests, availability challenges and DA payload repair. */
export const registerDaCommands = (program: Command): void => {
  program
    .command("availability-journal")
    .description(
      "Inspect persisted availability journal rows without mutation or chain authority",
    )
    .command("holds")
    .description(
      "Stream a bounded read-only inventory of every stored actor and deployment",
    )
    .requiredOption(
      "--journal <path>",
      "Existing canonical absolute SQLite journal file",
    )
    .action(runAvailabilityJournalHolds);

  const availabilityChallenge = program
    .command("availability-challenge")
    .description(
      "Operate and recover on-chain DA availability challenges with an isolated actor wallet",
    );

  for (const action of [
    "prepare",
    "open",
    "respond",
    "settle",
    "close",
    "timeout",
    "status",
    "recover",
  ] as const) {
    availabilityChallenge
      .command(action)
      .description(
        action === "timeout"
          ? "Advance expired tranche settlement, unavailable timeout and locked descendant removal"
          : action === "prepare"
            ? "Prepare a DA challenge opening input from any wallet"
            : `Run availability ${action}`,
      )
      .requiredOption(
        "--manifest <path>",
        "Verified finalized contract deployment manifest",
      )
      .requiredOption(
        "--journal <path>",
        "Absolute durable SQLite journal shared by this actor",
      )
      .requiredOption("--header-hash <hex>", "28-byte header hash")
      .requiredOption(
        "--wallet-seed-env <name>",
        "Explicit environment variable containing the dedicated actor mnemonic",
      )
      .option(
        "--collateral-out-ref <hash#index>",
        "Reserved actor plain ADA collateral",
      )
      .option(
        "--funding-out-ref <hash#index>",
        "Challenger opening input (bond, record, fee and queue top-up, with optional change) or removal fee funding",
      )
      .option(
        "--payload-file <path>",
        "Exact retained envelope bytes for a response",
      )
      .option(
        "--tranche-index <index>",
        "Respond on a specific active tranche",
        (value: string) =>
          parseNonNegativeIntegerOption(value, "--tranche-index"),
      )
      .action(
        async (
          options: AvailabilityChallengeCommand.AvailabilityCommandOptions,
        ) => {
          try {
            writeJson(
              await AvailabilityChallengeCommand.runAvailabilityChallengeCommand(
                action,
                options,
              ),
            );
          } catch (error) {
            failCli(`availability-challenge ${action}`, error);
          }
        },
      );
  }

  program
    .command("da-libp2p-generate-manifest")
    .description("Generate a target-specific libp2p DA runtime manifest")
    .requiredOption(
      "--target <target>",
      "Runtime target: producer or committee",
    )
    .requiredOption(
      "--profile <profile>",
      `Address profile: ${DA_LIBP2P_RUNTIME_PROFILES.join(", ")}`,
    )
    .requiredOption(
      "--contract-deployment-info <path>",
      "Finalized V1 contract deployment info path; deployment.fingerprint is its hub-oracle policy id",
    )
    .requiredOption(
      "--producer-libp2p-key-source <source>",
      "Producer DA_LIBP2P_PRIVATE_KEY_SOURCE",
    )
    .requiredOption(
      "--public-retained-da-libp2p-key-source <source>",
      "Dedicated non-signer DA_PUBLIC_RETAINED_DA_PRIVATE_KEY_SOURCE",
    )
    .requiredOption("--threshold <n>", "DA committee threshold")
    .option(
      "--committee-member <spec>",
      "Committee member as signerIndex,daVkey,libp2pKeySource,role+role[,[host:]port]; the endpoint overrides the shared committee address; repeatable",
      collectStringOption,
      [],
    )
    .requiredOption("--network <network>", "Exact Cardano network label")
    .option("--local-signer-index <n>", "Local committee signer index")
    .option(
      "--admitted-producer <multiaddr>",
      "A further operator's node the committee target admits, as /ip4|ip6|dns/<host>/tcp/<port>/p2p/<peer id>; repeatable",
      collectStringOption,
      [],
    )
    .option("--producer-port <port>", "Producer retrieval libp2p port")
    .option("--committee-port <port>", "Committee node libp2p port")
    .option(
      "--public-retained-da-port <port>",
      "Public retained-DA libp2p port",
    )
    .option(
      "--producer-service-name <name>",
      "Compose producer service DNS name",
    )
    .option(
      "--committee-service-name <name>",
      "Compose committee node service DNS name",
    )
    .option("--producer-public-host <host>", "Public producer DNS/IP")
    .option("--committee-public-host <host>", "Public committee node DNS/IP")
    .option(
      "--public-retained-da-public-host <host>",
      "Public retained-DA DNS/IP (defaults to --committee-public-host)",
    )
    .option("--out <path>", "Write manifest JSON to this path")
    .action(async (options) => {
      const opts =
        typeof options.opts === "function" ? options.opts() : options;
      try {
        const committeeMembers = parseDaLibp2pCommitteeMembers(
          opts.committeeMember,
        );
        if (committeeMembers.length === 0) {
          throw new Error("at least one --committee-member is required");
        }
        const manifest = await generateDaLibp2pRuntimeManifest({
          target: parseDaLibp2pRuntimeTarget(opts.target),
          profile: parseDaLibp2pRuntimeProfile(opts.profile),
          contractDeploymentInfoPath: opts.contractDeploymentInfo,
          producerPrivateKeySource: opts.producerLibp2pKeySource,
          publicRetainedDaPrivateKeySource:
            opts.publicRetainedDaLibp2pKeySource,
          committeeMembers,
          threshold: parsePositiveIntegerOption(opts.threshold, "--threshold"),
          network: opts.network,
          ...(typeof opts.localSignerIndex === "string"
            ? {
                localSignerIndex: parseNonNegativeIntegerOption(
                  opts.localSignerIndex,
                  "--local-signer-index",
                ),
              }
            : {}),
          ...(opts.admittedProducer.length > 0
            ? { admittedProducerMultiaddrs: opts.admittedProducer }
            : {}),
          ...(typeof opts.producerPort === "string"
            ? {
                producerPort: parsePositiveIntegerOption(
                  opts.producerPort,
                  "--producer-port",
                ),
              }
            : {}),
          ...(typeof opts.committeePort === "string"
            ? {
                committeePort: parsePositiveIntegerOption(
                  opts.committeePort,
                  "--committee-port",
                ),
              }
            : {}),
          ...(typeof opts.publicRetainedDaPort === "string"
            ? {
                publicRetainedDaPort: parsePositiveIntegerOption(
                  opts.publicRetainedDaPort,
                  "--public-retained-da-port",
                ),
              }
            : {}),
          ...(typeof opts.producerServiceName === "string"
            ? { producerServiceName: opts.producerServiceName }
            : {}),
          ...(typeof opts.committeeServiceName === "string"
            ? { committeeServiceName: opts.committeeServiceName }
            : {}),
          ...(typeof opts.producerPublicHost === "string"
            ? { producerPublicHost: opts.producerPublicHost }
            : {}),
          ...(typeof opts.committeePublicHost === "string"
            ? { committeePublicHost: opts.committeePublicHost }
            : {}),
          ...(typeof opts.publicRetainedDaPublicHost === "string"
            ? { publicRetainedDaPublicHost: opts.publicRetainedDaPublicHost }
            : {}),
        });
        if (typeof opts.out === "string" && opts.out.length > 0) {
          await writeDaLibp2pRuntimeManifest(opts.out, manifest);
        }
        writeJson(manifest);
      } catch (error) {
        failCli("da-libp2p-generate-manifest", error);
      }
    });

  program
    .command("da-libp2p-preflight")
    .description("Probe libp2p DA committee reachability from the producer")
    .option("--json", "Print machine-readable JSON", true)
    .option(
      "--mode <mode>",
      "Preflight mode: bind-listen validates producer listener binding before startup; dial-only probes peers without binding after startup",
      "bind-listen",
    )
    .option(
      "--env-file <path>",
      "Dotenv-compatible env file to apply before explicit --env overrides; repeatable",
      collectStringOption,
      [],
    )
    .option(
      "--env <KEY=VALUE>",
      "Explicit environment override; repeatable and applied after --env-file",
      collectStringOption,
      [],
    )
    .option(
      "--env-inheritance <mode>",
      "Environment inheritance mode: process or none",
      "process",
    )
    .action(async (options) => {
      const opts =
        typeof options.opts === "function" ? options.opts() : options;
      try {
        const { env } = await buildE2EProcessEnv({
          cwd: process.cwd(),
          envFiles: parseStringListOption(opts.envFile, "--env-file"),
          overrides: parseEnvOverrides(
            parseStringListOption(opts.env, "--env"),
          ),
          inherit: parseE2EEnvInheritanceOption(opts.envInheritance),
        });
        const report = await runDaLibp2pPreflightFromEnv(env, {
          mode: parseDaLibp2pPreflightMode(opts.mode),
        });
        writeJson(report);
        if (!report.passed) {
          process.exitCode = 1;
        }
      } catch (error) {
        failCli("da-libp2p-preflight", error);
      }
    });

  program
    .command("db:backfill-da-payloads")
    .description(
      "Safely materialize missing DA payload rows from finalized pending-block journals",
    )
    .option(
      "--header-hash <hex>",
      "Optional 28-byte finalized block header hash to backfill",
    )
    .option(
      "--limit <count>",
      "Maximum number of missing finalized journals to scan",
      "100",
    )
    .action(async (_args, options) => {
      let headerHash: string | undefined;
      let limit: number;
      try {
        headerHash = parseOptionalHeaderHashOption(options.opts().headerHash);
        limit = parsePositiveIntegerOption(options.opts().limit, "--limit");
      } catch (error) {
        failCli("db:backfill-da-payloads", error);
        return;
      }

      const mainEffect = provideDatabaseServices(
        backfillMissingDaPayloadsFromAppliedJournals({
          headerHash:
            headerHash === undefined
              ? undefined
              : Buffer.from(headerHash, "hex"),
          limit,
        }).pipe(tapJson()),
      );

      runCliEffect(mainEffect);
    });
};
