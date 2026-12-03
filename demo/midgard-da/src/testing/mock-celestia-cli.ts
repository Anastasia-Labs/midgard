#!/usr/bin/env node
import { realpathSync } from "node:fs";
import { fileURLToPath } from "node:url";

import { DEFAULT_CELESTIA_MAX_ENVELOPE_BYTES } from "../adapters/celestia.js";
import { MockCelestiaServer } from "./mock-celestia-server.js";

export type MockCelestiaCliConfig = {
  readonly host: string;
  readonly port: number;
  readonly authToken?: string;
  readonly latencyMs: number;
  readonly maxBlobBytes: number;
  readonly dataDir?: string;
  readonly stdinWatchdog: boolean;
};

export type MockCelestiaCliParseResult =
  | { readonly kind: "help" }
  | { readonly kind: "run"; readonly config: MockCelestiaCliConfig };

export const MOCK_CELESTIA_CLI_HELP = `midgard-celestia-mock - standalone Celestia JSON-RPC v0.34.4 mock server

Usage:
  midgard-celestia-mock [options]

Options:
  --listen <host:port>       Address to bind (default: 127.0.0.1:26658)
  --auth-token-env <VAR>     Env var holding required Bearer token (never pass token on argv)
  --latency-ms <n>           Artificial delay added to blob.Submit in ms (default: 0)
  --max-blob-bytes <n>       Maximum blob payload size in bytes (default: ${DEFAULT_CELESTIA_MAX_ENVELOPE_BYTES.toString()})
  --data-dir <path>          Persist blobs and height index to disk across restarts
  --stdin-watchdog           Exit cleanly when stdin closes (parent process watchdog)
  -h, --help                 Show this help message
`;

const parseHostPort = (raw: string): { host: string; port: number } => {
  const lastColon = raw.lastIndexOf(":");
  if (lastColon <= 0 || lastColon === raw.length - 1) {
    throw new Error(`--listen must be <host:port>, got "${raw}"`);
  }
  const host = raw.slice(0, lastColon).replace(/^\[|\]$/gu, "");
  const portText = raw.slice(lastColon + 1);
  if (!/^\d+$/u.test(portText)) {
    throw new Error(`--listen port must be 0..65535, got "${portText}"`);
  }
  const port = Number(portText);
  if (!Number.isSafeInteger(port) || port < 0 || port > 65_535) {
    throw new Error(`--listen port must be 0..65535, got "${portText}"`);
  }
  return { host, port };
};

const parseNonNegativeInt = (raw: string, flag: string): number => {
  if (!/^\d+$/u.test(raw)) {
    throw new Error(`${flag} must be a non-negative integer, got "${raw}"`);
  }
  const value = Number(raw);
  if (!Number.isSafeInteger(value)) {
    throw new Error(`${flag} must be a safe integer, got "${raw}"`);
  }
  return value;
};

export const parseMockCelestiaCliArgs = (
  argv: readonly string[],
  env: Readonly<Record<string, string | undefined>> = process.env,
): MockCelestiaCliParseResult => {
  let host = "127.0.0.1";
  let port = 26_658;
  let authTokenEnv: string | undefined;
  let latencyMs = 0;
  let maxBlobBytes = DEFAULT_CELESTIA_MAX_ENVELOPE_BYTES;
  let dataDir: string | undefined;
  let stdinWatchdog = false;

  const requireValue = (flag: string, index: number): string => {
    const value = argv[index + 1];
    if (value === undefined || value.startsWith("-")) {
      throw new Error(`${flag} requires a value`);
    }
    return value;
  };

  for (let i = 0; i < argv.length; i += 1) {
    const arg = argv[i]!;
    switch (arg) {
      case "-h":
      case "--help":
        return { kind: "help" };
      case "--listen": {
        const parsed = parseHostPort(requireValue(arg, i));
        host = parsed.host;
        port = parsed.port;
        i += 1;
        break;
      }
      case "--auth-token-env": {
        const name = requireValue(arg, i);
        if (!/^[A-Za-z_][A-Za-z0-9_]*$/u.test(name)) {
          throw new Error(
            `--auth-token-env must name an environment variable, got "${name}"`,
          );
        }
        authTokenEnv = name;
        i += 1;
        break;
      }
      case "--latency-ms": {
        latencyMs = parseNonNegativeInt(requireValue(arg, i), arg);
        i += 1;
        break;
      }
      case "--max-blob-bytes": {
        maxBlobBytes = parseNonNegativeInt(requireValue(arg, i), arg);
        if (maxBlobBytes <= 0) {
          throw new Error("--max-blob-bytes must be positive");
        }
        i += 1;
        break;
      }
      case "--data-dir": {
        const value = requireValue(arg, i).trim();
        if (value.length === 0) {
          throw new Error("--data-dir must be a non-empty path");
        }
        dataDir = value;
        i += 1;
        break;
      }
      case "--stdin-watchdog":
        stdinWatchdog = true;
        break;
      default:
        throw new Error(`Unknown option: ${arg}`);
    }
  }

  let authToken: string | undefined;
  if (authTokenEnv !== undefined) {
    const value = env[authTokenEnv];
    if (value === undefined || value.length === 0) {
      throw new Error(
        `Environment variable ${authTokenEnv} (from --auth-token-env) is missing or empty`,
      );
    }
    authToken = value;
  }

  return {
    kind: "run",
    config: {
      host,
      port,
      ...(authToken !== undefined ? { authToken } : {}),
      latencyMs,
      maxBlobBytes,
      ...(dataDir !== undefined ? { dataDir } : {}),
      stdinWatchdog,
    },
  };
};

export type MockCelestiaCliIo = {
  readonly stdout?: Pick<NodeJS.WriteStream, "write">;
  readonly stdin?: NodeJS.ReadableStream;
  readonly registerSignals?: boolean;
  readonly onExit?: (code: number) => void;
};

export const runMockCelestiaCli = async (
  argv: readonly string[] = process.argv.slice(2),
  env: Readonly<Record<string, string | undefined>> = process.env,
  io: MockCelestiaCliIo = {},
): Promise<MockCelestiaServer | undefined> => {
  const stdout = io.stdout ?? process.stdout;
  const stdin = io.stdin ?? process.stdin;
  const registerSignals = io.registerSignals ?? true;
  const onExit =
    io.onExit ??
    ((code: number) => {
      process.exit(code);
    });

  const parsed = parseMockCelestiaCliArgs(argv, env);
  if (parsed.kind === "help") {
    stdout.write(MOCK_CELESTIA_CLI_HELP);
    return undefined;
  }
  const { config } = parsed;
  const server = new MockCelestiaServer({
    ...(config.authToken !== undefined ? { authToken: config.authToken } : {}),
    latencyMs: config.latencyMs,
    maxBlobBytes: config.maxBlobBytes,
    ...(config.dataDir !== undefined ? { dataDir: config.dataDir } : {}),
  });
  const url = await server.start(config.host, config.port);
  stdout.write(
    `${JSON.stringify({
      event: "listening",
      url,
      auth: config.authToken !== undefined,
      latencyMs: config.latencyMs,
      maxBlobBytes: config.maxBlobBytes,
      persisted: config.dataDir !== undefined,
      headHeight: server.headHeight.toString(),
    })}\n`,
  );

  let closing = false;
  const shutdown = () => {
    if (closing) return;
    closing = true;
    void server.close().finally(() => {
      onExit(0);
    });
  };
  if (registerSignals) {
    process.once("SIGINT", shutdown);
    process.once("SIGTERM", shutdown);
  }
  if (config.stdinWatchdog) {
    stdin.resume();
    stdin.once("end", shutdown);
    stdin.once("close", shutdown);
  }
  return server;
};

const isDirectExecution = (): boolean => {
  const invoked = process.argv[1];
  if (invoked === undefined) return false;
  try {
    return (
      realpathSync(invoked) === realpathSync(fileURLToPath(import.meta.url))
    );
  } catch {
    return false;
  }
};

if (isDirectExecution()) {
  runMockCelestiaCli().catch((error: unknown) => {
    process.stderr.write(
      `midgard-celestia-mock: ${error instanceof Error ? error.message : String(error)}\n`,
    );
    process.exit(1);
  });
}
