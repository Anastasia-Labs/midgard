import { createHash } from "node:crypto";
import { readFileSync, statSync } from "node:fs";

import { DaError } from "../errors.js";
import { CelestiaDaBackend } from "./celestia.js";
import { HttpCelestiaRpcAdapter } from "./celestia-http-rpc.js";

export type CelestiaEnvRole = "publish" | "read";

export type CelestiaEnvConfig = {
  readonly writeUrl?: string;
  readonly readUrls: readonly string[];
  readonly authToken?: string;
  readonly readAuthToken?: string;
  readonly timeoutMs?: number;
  readonly gasPrice?: number;
  /**
   * SHA-256 fingerprint of all resolved Celestia connection settings (with
   * secrets hashed rather than embedded) for safe backend caching.
   */
  readonly cacheKey: string;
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

const sha256Hex = (value: string): string =>
  createHash("sha256").update(value, "utf8").digest("hex");

const validateHttpUrl = (raw: string, envVarName: string): string => {
  const trimmed = raw.trim();
  if (!trimmed.startsWith("http://") && !trimmed.startsWith("https://")) {
    throw new DaError(
      "config",
      `${envVarName} must start with http:// or https://, got "${trimmed}"`,
    );
  }
  try {
    new URL(trimmed);
  } catch (cause) {
    throw new DaError(
      "config",
      `${envVarName} is not a valid URL: "${trimmed}"`,
      { cause },
    );
  }
  return trimmed;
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
  const token = raw.trim();
  if (token.length === 0) {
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
  if (explicitOverride !== undefined) {
    const trimmed = explicitOverride.trim();
    return trimmed.length > 0 ? trimmed : undefined;
  }
  const inline = env[inlineKey]?.trim() ?? "";
  const filePath = env[fileKey]?.trim() ?? "";
  if (inline.length > 0 && filePath.length > 0) {
    throw new DaError(
      "config",
      `Set only one of ${inlineKey} or ${fileKey}, not both`,
    );
  }
  if (filePath.length > 0) {
    return readTokenFile(filePath, fileKey);
  }
  return inline.length > 0 ? inline : undefined;
};

const parseTimeoutMs = (raw: string | undefined): number | undefined => {
  const trimmed = raw?.trim();
  if (trimmed === undefined || trimmed.length === 0) return undefined;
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
  const trimmed = raw?.trim();
  if (trimmed === undefined || trimmed.length === 0) return undefined;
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
  const trimmed = raw?.trim();
  if (trimmed === undefined || trimmed.length === 0) return undefined;
  return trimmed.split(",").map((part) => {
    const candidate = part.trim();
    if (candidate.length === 0) {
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
 * - In `role: "read"` mode, an explicit `celestiaRpcUrl` override takes
 *   precedence; otherwise `CELESTIA_READ_URLS` is used without reading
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

  let writeUrl: string | undefined;
  let readUrls: readonly string[];
  let authToken: string | undefined;
  let readAuthToken: string | undefined;
  let gasPrice: number | undefined;

  if (role === "read") {
    const explicitOverrideUrl = options.celestiaRpcUrl?.trim();
    if (explicitOverrideUrl !== undefined && explicitOverrideUrl.length > 0) {
      readUrls = [validateHttpUrl(explicitOverrideUrl, "CELESTIA_RPC_URL")];
      readAuthToken = resolveAuthToken(
        env,
        "CELESTIA_AUTH_TOKEN",
        "CELESTIA_AUTH_TOKEN_FILE",
        options.celestiaAuthToken,
      );
    } else {
      const explicitReadUrls = parseReadUrls(env.CELESTIA_READ_URLS);
      if (explicitReadUrls !== undefined) {
        readUrls = explicitReadUrls;
        readAuthToken = resolveAuthToken(
          env,
          "CELESTIA_READ_AUTH_TOKEN",
          "CELESTIA_READ_AUTH_TOKEN_FILE",
          options.celestiaAuthToken,
        );
      } else {
        const fallbackUrl = env.CELESTIA_RPC_URL?.trim();
        if (fallbackUrl === undefined || fallbackUrl.length === 0) {
          throw new DaError(
            "config",
            "celestia-v1 deployment requires CELESTIA_RPC_URL or CELESTIA_READ_URLS to be configured for DA retrieval",
          );
        }
        readUrls = [validateHttpUrl(fallbackUrl, "CELESTIA_RPC_URL")];
        readAuthToken = resolveAuthToken(
          env,
          "CELESTIA_AUTH_TOKEN",
          "CELESTIA_AUTH_TOKEN_FILE",
          options.celestiaAuthToken,
        );
      }
    }
  } else {
    const rawWriteUrl = (
      options.celestiaRpcUrl ?? env.CELESTIA_RPC_URL
    )?.trim();
    if (rawWriteUrl === undefined || rawWriteUrl.length === 0) {
      throw new DaError(
        "config",
        "CELESTIA_RPC_URL is required for celestia-v1 DA deployments",
      );
    }
    writeUrl = validateHttpUrl(rawWriteUrl, "CELESTIA_RPC_URL");
    authToken = resolveAuthToken(
      env,
      "CELESTIA_AUTH_TOKEN",
      "CELESTIA_AUTH_TOKEN_FILE",
      options.celestiaAuthToken,
    );
    const explicitReadUrls = parseReadUrls(env.CELESTIA_READ_URLS);
    readUrls = explicitReadUrls ?? [writeUrl];
    readAuthToken =
      explicitReadUrls !== undefined
        ? resolveAuthToken(
            env,
            "CELESTIA_READ_AUTH_TOKEN",
            "CELESTIA_READ_AUTH_TOKEN_FILE",
          )
        : authToken;
    gasPrice = parseGasPrice(env.CELESTIA_GAS_PRICE);
  }

  const cacheKey = sha256Hex(
    JSON.stringify({
      role,
      writeUrl: writeUrl ?? null,
      readUrls,
      timeoutMs: timeoutMs ?? null,
      gasPrice: gasPrice ?? null,
      authHash: authToken === undefined ? null : sha256Hex(authToken),
      readAuthHash:
        readAuthToken === undefined ? null : sha256Hex(readAuthToken),
    }),
  );

  return {
    ...(writeUrl === undefined ? {} : { writeUrl }),
    readUrls,
    ...(authToken === undefined ? {} : { authToken }),
    ...(readAuthToken === undefined ? {} : { readAuthToken }),
    ...(timeoutMs === undefined ? {} : { timeoutMs }),
    ...(gasPrice === undefined ? {} : { gasPrice }),
    cacheKey,
  };
};

type CelestiaBackendManifestInput = {
  readonly deploymentIdentity: string;
  readonly verifierScriptHash: string;
  readonly namespace: Uint8Array;
  readonly maxEnvelopeBytes?: number;
  readonly fetchImpl?: typeof globalThis.fetch;
};

export type CreateCelestiaDaBackendFromEnvInput = CelestiaBackendManifestInput &
  (
    | {
        /** Pre-resolved config from `resolveCelestiaEnvConfig` (avoids re-reading token files on cache miss). */
        readonly resolvedConfig: CelestiaEnvConfig;
      }
    | ({
        readonly resolvedConfig?: undefined;
        readonly env?: Readonly<Record<string, string | undefined>>;
      } & ResolveCelestiaEnvOptions)
  );

/**
 * Constructs a `CelestiaDaBackend` (with multi-endpoint `readRpcs` failover and
 * token-file auth) directly from manifest parameters and environment settings.
 */
export const createCelestiaDaBackendFromEnv = (
  input: CreateCelestiaDaBackendFromEnvInput,
): CelestiaDaBackend => {
  const config =
    input.resolvedConfig ?? resolveCelestiaEnvConfig(input.env, input);

  const makeAdapter = (url: string, token?: string): HttpCelestiaRpcAdapter =>
    new HttpCelestiaRpcAdapter({
      url,
      ...(token === undefined ? {} : { authToken: token }),
      ...(config.timeoutMs === undefined
        ? {}
        : { timeoutMs: config.timeoutMs }),
      ...(input.fetchImpl === undefined ? {} : { fetchImpl: input.fetchImpl }),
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
    namespace: input.namespace,
    ...(writeRpc === undefined ? {} : { rpc: writeRpc }),
    readRpcs,
    ...(input.maxEnvelopeBytes === undefined
      ? {}
      : { maxEnvelopeBytes: input.maxEnvelopeBytes }),
    ...(config.gasPrice === undefined ? {} : { gasPrice: config.gasPrice }),
  });
};
