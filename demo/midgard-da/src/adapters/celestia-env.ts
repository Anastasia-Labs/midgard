import { readFileSync, statSync } from "node:fs";

import { DaError } from "../errors.js";
import { CelestiaDaBackend } from "./celestia.js";
import {
  HttpCelestiaRpcAdapter,
  validateHttpUrl,
} from "./celestia-http-rpc.js";

export type CelestiaEnvRole = "publish" | "read";

export type CelestiaEnvConfig = {
  readonly writeUrl?: string;
  readonly readUrls: readonly string[];
  readonly authToken?: string;
  readonly readAuthToken?: string;
  readonly timeoutMs?: number;
  readonly gasPrice?: number;
};

export type ResolveCelestiaEnvOptions = {
  /**
   * `"publish"` requires `CELESTIA_RPC_URL`; `"read"` accepts explicit
   * `celestiaRpcUrl`, `CELESTIA_READ_URLS`, or `CELESTIA_RPC_URL`.
   * Defaults to `"publish"`.
   */
  readonly role?: CelestiaEnvRole;
  readonly celestiaRpcUrl?: string;
  readonly celestiaAuthToken?: string;
};

const nonEmpty = (value: string | undefined): string | undefined => {
  const trimmed = value?.trim();
  return trimmed !== undefined && trimmed.length > 0 ? trimmed : undefined;
};

const readTokenFile = (filePath: string, envVarName: string): string => {
  let raw: string;
  try {
    const stat = statSync(filePath);
    if (!stat.isFile()) {
      throw new DaError(
        "config",
        `${envVarName} path "${filePath}" must be a regular file`,
      );
    }
    if (process.platform !== "win32" && (stat.mode & 0o077) !== 0) {
      throw new DaError(
        "config",
        `${envVarName} file "${filePath}" must not be accessible by group or others (expected mode 0600)`,
      );
    }
    raw = readFileSync(filePath, "utf8");
  } catch (cause) {
    if (cause instanceof DaError) throw cause;
    throw new DaError(
      "config",
      `${envVarName} file "${filePath}" could not be read: ${cause instanceof Error ? cause.message : String(cause)}`,
      { cause },
    );
  }
  const token = nonEmpty(raw);
  if (token === undefined) {
    throw new DaError("config", `${envVarName} file "${filePath}" is empty`);
  }
  return token;
};

const resolveAuthToken = (
  env: Readonly<Record<string, string | undefined>>,
  inlineKey: string,
  fileKey: string,
  explicitOverride?: string,
): string | undefined => {
  const override = nonEmpty(explicitOverride);
  if (override !== undefined) return override;
  const inline = nonEmpty(env[inlineKey]);
  const filePath = nonEmpty(env[fileKey]);
  if (inline !== undefined && filePath !== undefined) {
    throw new DaError(
      "config",
      `Set only one of ${inlineKey} or ${fileKey}, not both`,
    );
  }
  return filePath !== undefined ? readTokenFile(filePath, fileKey) : inline;
};

const parseTimeoutMs = (raw: string | undefined): number | undefined => {
  const trimmed = nonEmpty(raw);
  if (trimmed === undefined) return undefined;
  const parsed = /^[1-9][0-9]*$/u.test(trimmed) ? Number(trimmed) : Number.NaN;
  if (!Number.isSafeInteger(parsed)) {
    throw new DaError(
      "config",
      `CELESTIA_RPC_TIMEOUT_MS must be a positive safe integer, got "${trimmed}"`,
    );
  }
  return parsed;
};

const parseGasPrice = (raw: string | undefined): number | undefined => {
  const trimmed = nonEmpty(raw);
  if (trimmed === undefined) return undefined;
  const parsed = /^(?:0|[1-9][0-9]*)(?:\.[0-9]+)?(?:[eE][+-]?[0-9]+)?$/u.test(
    trimmed,
  )
    ? Number(trimmed)
    : Number.NaN;
  if (!Number.isFinite(parsed)) {
    throw new DaError(
      "config",
      `CELESTIA_GAS_PRICE must be a non-negative finite number, got "${trimmed}"`,
    );
  }
  return parsed;
};

const parseReadUrls = (
  raw: string | undefined,
): readonly string[] | undefined => {
  const trimmed = nonEmpty(raw);
  if (trimmed === undefined) return undefined;
  return trimmed.split(",").map((part) => {
    const candidate = nonEmpty(part);
    if (candidate === undefined) {
      throw new DaError(
        "config",
        "CELESTIA_READ_URLS must not contain empty entries",
      );
    }
    return validateHttpUrl(candidate, "CELESTIA_READ_URLS");
  });
};

/**
 * Resolves and validates Celestia RPC environment settings across publishers
 * (`mg-sequencer`) and keyless readers (`midgard-replica`, `mg-challenger`,
 * `mg-node`).
 *
 * Security & precedence invariants:
 * - `CELESTIA_AUTH_TOKEN_FILE` and `CELESTIA_READ_AUTH_TOKEN_FILE` must be
 *   regular files with mode `0600` (no group/other bits on POSIX).
 * - In `role: "read"` mode, a non-empty `celestiaRpcUrl` override takes
 *   precedence; otherwise `CELESTIA_READ_URLS` is used without touching
 *   write-side `CELESTIA_RPC_URL` or `CELESTIA_AUTH_TOKEN(_FILE)`.
 * - In `role: "publish"` mode, when separate `CELESTIA_READ_URLS` are set,
 *   the write bearer token is never forwarded to those read endpoints unless
 *   `CELESTIA_READ_AUTH_TOKEN(_FILE)` is explicitly configured.
 */
export const resolveCelestiaEnvConfig = (
  env: Readonly<Record<string, string | undefined>> = process.env,
  options: ResolveCelestiaEnvOptions = {},
): CelestiaEnvConfig => {
  const role: CelestiaEnvRole = options.role ?? "publish";
  const timeoutMs = parseTimeoutMs(env.CELESTIA_RPC_TIMEOUT_MS);

  if (role === "read") {
    const overrideUrl = nonEmpty(options.celestiaRpcUrl);
    const explicitReadUrls =
      overrideUrl === undefined
        ? parseReadUrls(env.CELESTIA_READ_URLS)
        : undefined;
    if (explicitReadUrls !== undefined) {
      return {
        readUrls: explicitReadUrls,
        readAuthToken: resolveAuthToken(
          env,
          "CELESTIA_READ_AUTH_TOKEN",
          "CELESTIA_READ_AUTH_TOKEN_FILE",
          options.celestiaAuthToken,
        ),
        timeoutMs,
      };
    }
    const singleUrl = overrideUrl ?? nonEmpty(env.CELESTIA_RPC_URL);
    if (singleUrl === undefined) {
      throw new DaError(
        "config",
        "celestia-v1 deployment requires CELESTIA_RPC_URL or CELESTIA_READ_URLS to be configured for DA retrieval",
      );
    }
    return {
      readUrls: [validateHttpUrl(singleUrl, "CELESTIA_RPC_URL")],
      readAuthToken: resolveAuthToken(
        env,
        "CELESTIA_AUTH_TOKEN",
        "CELESTIA_AUTH_TOKEN_FILE",
        options.celestiaAuthToken,
      ),
      timeoutMs,
    };
  }

  const rawWriteUrl =
    nonEmpty(options.celestiaRpcUrl) ?? nonEmpty(env.CELESTIA_RPC_URL);
  if (rawWriteUrl === undefined) {
    throw new DaError(
      "config",
      "CELESTIA_RPC_URL is required for celestia-v1 DA deployments",
    );
  }
  const writeUrl = validateHttpUrl(rawWriteUrl, "CELESTIA_RPC_URL");
  const authToken = resolveAuthToken(
    env,
    "CELESTIA_AUTH_TOKEN",
    "CELESTIA_AUTH_TOKEN_FILE",
    options.celestiaAuthToken,
  );
  const explicitReadUrls = parseReadUrls(env.CELESTIA_READ_URLS);
  const readUrls = explicitReadUrls ?? [writeUrl];
  const readAuthToken =
    explicitReadUrls !== undefined
      ? resolveAuthToken(
          env,
          "CELESTIA_READ_AUTH_TOKEN",
          "CELESTIA_READ_AUTH_TOKEN_FILE",
        )
      : authToken;

  return {
    writeUrl,
    readUrls,
    authToken,
    readAuthToken,
    timeoutMs,
    gasPrice: parseGasPrice(env.CELESTIA_GAS_PRICE),
  };
};

export type CreateCelestiaDaBackendFromEnvInput = {
  readonly deploymentIdentity: string;
  readonly verifierScriptHash: string;
  readonly authorityKeyHash?: string;
  readonly namespace: Uint8Array;
  readonly maxEnvelopeBytes?: number;
  readonly env?: Readonly<Record<string, string | undefined>>;
  readonly fetchImpl?: typeof globalThis.fetch;
} & ResolveCelestiaEnvOptions;

/**
 * Constructs a `CelestiaDaBackend` (with multi-endpoint `readRpcs` failover and
 * token-file auth) directly from manifest parameters and environment settings.
 */
export const createCelestiaDaBackendFromEnv = (
  input: CreateCelestiaDaBackendFromEnvInput,
): CelestiaDaBackend => {
  const config = resolveCelestiaEnvConfig(input.env, input);
  const makeAdapter = (url: string, authToken?: string) =>
    new HttpCelestiaRpcAdapter({
      url,
      authToken,
      timeoutMs: config.timeoutMs,
      fetchImpl: input.fetchImpl,
    });

  const readRpcs = config.readUrls.map((url) =>
    makeAdapter(url, config.readAuthToken),
  );
  const writeRpc =
    config.writeUrl === undefined
      ? undefined
      : config.readUrls.length === 1 &&
          config.readUrls[0] === config.writeUrl &&
          config.readAuthToken === config.authToken
        ? readRpcs[0]
        : makeAdapter(config.writeUrl, config.authToken);

  return new CelestiaDaBackend({
    deploymentIdentity: input.deploymentIdentity,
    verifierScriptHash: input.verifierScriptHash,
    authorityKeyHash: input.authorityKeyHash,
    namespace: input.namespace,
    rpc: writeRpc,
    readRpcs,
    maxEnvelopeBytes: input.maxEnvelopeBytes,
    gasPrice: config.gasPrice,
  });
};
