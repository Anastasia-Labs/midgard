import { type Command, Option } from "commander";
import {
  failCli,
  parsePositiveIntegerOption,
  writeJson,
} from "mg-sequencer/commands/cli-runtime";

const optInt = (value: unknown, flag: string): number | undefined =>
  typeof value === "string"
    ? parsePositiveIntegerOption(value, flag)
    : undefined;

/** `celestia-devnet`: a local Celestia DA network. */
export const registerCelestiaDevnetCommands = (program: Command): void => {
  const celestiaDevnet = program
    .command("celestia-devnet")
    .description(
      "Start, inspect, or stop a local Celestia DA instance (mock or local celestia-appd + celestia bridge)",
    );

  celestiaDevnet
    .command("up")
    .description("Start or idempotently continue a local Celestia DA instance")
    .requiredOption(
      "--home <dir>",
      "Directory holding Celestia state, logs, bridge-token (0600), and celestia.json",
    )
    .addOption(
      new Option(
        "--mode <mode>",
        "Backend mode: mock (persistent midgard-celestia-mock) or local-node (celestia-appd + celestia bridge)",
      )
        .choices(["mock", "local-node"])
        .default("mock"),
    )
    .option(
      "--bridge-port <port>",
      "Bridge / mock JSON-RPC port on 127.0.0.1 (default: 26758)",
    )
    .option(
      "--rpc-port <port>",
      "Validator Tendermint RPC port (local-node only, default: 26757)",
    )
    .option(
      "--grpc-port <port>",
      "Validator gRPC port (local-node only, default: 9190)",
    )
    .option(
      "--chain-id <id>",
      "Chain ID (local-node only, default: midgard-devnet)",
    )
    .option(
      "--bin-dir <dir>",
      "Directory holding celestia-appd and celestia binaries (local-node only)",
    )
    .option("--max-blob-bytes <bytes>", "Maximum blob bytes (mock only)")
    .option("--ready-timeout-ms <ms>", "Readiness timeout in milliseconds")
    .action(async (opts) => {
      try {
        const { ensureLocalCelestia } = await import(
          "./devnet-stack/celestia.js"
        );
        const bridge = optInt(opts.bridgePort, "--bridge-port");
        const readyTimeoutMs = optInt(
          opts.readyTimeoutMs,
          "--ready-timeout-ms",
        );
        if (opts.mode === "mock") {
          for (const [flag, value] of [
            ["--rpc-port", opts.rpcPort],
            ["--grpc-port", opts.grpcPort],
            ["--chain-id", opts.chainId],
            ["--bin-dir", opts.binDir],
          ] as const) {
            if (value !== undefined) {
              throw new Error(`${flag} is only valid with --mode local-node`);
            }
          }
          writeJson(
            await ensureLocalCelestia({
              home: opts.home,
              mode: "mock",
              ports: { bridge },
              maxBlobBytes: optInt(opts.maxBlobBytes, "--max-blob-bytes"),
              readyTimeoutMs,
            }),
          );
        } else {
          if (opts.maxBlobBytes !== undefined) {
            throw new Error("--max-blob-bytes is only valid with --mode mock");
          }
          writeJson(
            await ensureLocalCelestia({
              home: opts.home,
              mode: "local-node",
              ports: {
                bridge,
                rpc: optInt(opts.rpcPort, "--rpc-port"),
                grpc: optInt(opts.grpcPort, "--grpc-port"),
              },
              chainId: opts.chainId,
              binDir: opts.binDir,
              readyTimeoutMs,
            }),
          );
        }
      } catch (error) {
        failCli("celestia-devnet up", error);
      }
    });

  celestiaDevnet
    .command("status")
    .description(
      "Report liveness and header.NetworkHead readiness for a local Celestia home",
    )
    .requiredOption("--home <dir>", "Celestia devnet home directory")
    .action(async (opts) => {
      try {
        const { localCelestiaStatus } = await import(
          "./devnet-stack/celestia.js"
        );
        writeJson(await localCelestiaStatus(opts.home));
      } catch (error) {
        failCli("celestia-devnet status", error);
      }
    });

  celestiaDevnet
    .command("down")
    .description(
      "Stop owned local Celestia processes under --home (preserves chain data unless --reset)",
    )
    .requiredOption("--home <dir>", "Celestia devnet home directory")
    .option("--reset", "Also remove --home after stopping processes", false)
    .action(async (opts) => {
      try {
        const { stopLocalCelestia } = await import(
          "./devnet-stack/celestia.js"
        );
        const reset = opts.reset === true;
        writeJson({
          stopped: await stopLocalCelestia(opts.home, { reset }),
          reset,
        });
      } catch (error) {
        failCli("celestia-devnet down", error);
      }
    });
};
