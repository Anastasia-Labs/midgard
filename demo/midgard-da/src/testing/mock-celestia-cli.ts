#!/usr/bin/env node
import { realpathSync } from "node:fs";
import { fileURLToPath } from "node:url";
import { parseArgs } from "node:util";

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

const MOCK_CELESTIA_CLI_HELP = `midgard-celestia-mock - standalone Celestia JSON-RPC v0.34.4 mock server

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

const parseNonNegativeInt = (raw: string, flag: string): number => {
  const value = /^\d+$/u.test(raw) ? Number(raw) : Number.NaN;
  if (!Number.isSafeInteger(value)) {
    throw new Error(`${flag} must be a non-negative integer, got "${raw}"`);
  }
  return value;
};

const parseHostPort = (raw: string): { host: string; port: number } => {
  const lastColon = raw.lastIndexOf(":");
  if (lastColon <= 0 || lastColon === raw.length - 1) {
    throw new Error(`--listen must be <host:port>, got "${raw}"`);
  }
  const host = raw.slice(0, lastColon).replace(/^\[|\]$/gu, "");
  const port = parseNonNegativeInt(raw.slice(lastColon + 1), "--listen port");
  if (port > 65_535) {
    throw new Error(`--listen port must be 0..65535, got "${port.toString()}"`);
  }
  return { host, port };
};

export const parseMockCelestiaCliArgs = (
  argv: readonly string[],
  env: Readonly<Record<string, string | undefined>> = process.env,
): MockCelestiaCliParseResult => {
  const { values } = parseArgs({
    args: [...argv],
    options: {
      help: { type: "boolean", short: "h", default: false },
      listen: { type: "string", default: "127.0.0.1:26658" },
      "auth-token-env": { type: "string" },
      "latency-ms": { type: "string", default: "0" },
      "max-blob-bytes": {
        type: "string",
        default: DEFAULT_CELESTIA_MAX_ENVELOPE_BYTES.toString(),
      },
      "data-dir": { type: "string" },
      "stdin-watchdog": { type: "boolean", default: false },
    },
    strict: true,
    allowPositionals: false,
  });

  if (values.help) return { kind: "help" };

  const { host, port } = parseHostPort(values.listen);
  const latencyMs = parseNonNegativeInt(values["latency-ms"], "--latency-ms");
  const maxBlobBytes = parseNonNegativeInt(
    values["max-blob-bytes"],
    "--max-blob-bytes",
  );
  if (maxBlobBytes <= 0) {
    throw new Error("--max-blob-bytes must be positive");
  }

  let dataDir: string | undefined;
  if (values["data-dir"] !== undefined) {
    dataDir = values["data-dir"].trim();
    if (dataDir.length === 0) {
      throw new Error("--data-dir must be a non-empty path");
    }
  }

  let authToken: string | undefined;
  const authTokenEnv = values["auth-token-env"];
  if (authTokenEnv !== undefined) {
    if (!/^[A-Za-z_][A-Za-z0-9_]*$/u.test(authTokenEnv)) {
      throw new Error(
        `--auth-token-env must name an environment variable, got "${authTokenEnv}"`,
      );
    }
    const token = env[authTokenEnv];
    if (token === undefined || token.length === 0) {
      throw new Error(
        `Environment variable ${authTokenEnv} (from --auth-token-env) is missing or empty`,
      );
    }
    authToken = token;
  }

  return {
    kind: "run",
    config: {
      host,
      port,
      authToken,
      latencyMs,
      maxBlobBytes,
      dataDir,
      stdinWatchdog: values["stdin-watchdog"],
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
  const onExit = io.onExit ?? ((code: number) => process.exit(code));

  const parsed = parseMockCelestiaCliArgs(argv, env);
  if (parsed.kind === "help") {
    stdout.write(MOCK_CELESTIA_CLI_HELP);
    return undefined;
  }
  const { config } = parsed;
  const server = new MockCelestiaServer({
    authToken: config.authToken,
    latencyMs: config.latencyMs,
    maxBlobBytes: config.maxBlobBytes,
    dataDir: config.dataDir,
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
    void server.close().then(
      () => onExit(0),
      () => onExit(1),
    );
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
