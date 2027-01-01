import { type Env } from "./config.committee-config.js";
import { normalizeHex } from "./utils/hex.js";

export const requireEnv = (env: Env, name: string): string => {
  const value = env[name];
  if (value === undefined || value.trim() === "") {
    throw new Error(`${name} is required`);
  }
  return value.trim();
};

export const optionalNonEmpty = (
  value: string | undefined,
): string | undefined => {
  const trimmed = value?.trim();
  return trimmed === undefined || trimmed === "" ? undefined : trimmed;
};

export const optionalKeySource = (
  value: string | undefined,
  name: string,
): string | undefined => {
  const source = optionalNonEmpty(value);
  if (source === undefined) {
    return undefined;
  }
  validateKeySourceSyntax(source, name);
  return source;
};

const validateKeySourceSyntax = (source: string, name: string): void => {
  const prefixedSources = [
    "file:",
    "seed:",
    "mnemonic:",
    "private-key:",
    "privateKey:",
  ];
  for (const prefix of prefixedSources) {
    if (source === prefix) {
      throw new Error(`${name} must include a value after ${prefix}`);
    }
  }
};

export const validateLibp2pPrivateKeySource = (
  source: string,
  name: string,
): void => {
  if (source.startsWith("seed:")) {
    normalizeHex(source.slice("seed:".length), {
      fieldName: `${name} seed`,
      byteLength: 32,
    });
    return;
  }
  if (source.startsWith("hex:")) {
    const encoded = source.slice("hex:".length);
    if (encoded.length === 0) {
      throw new Error(`${name} must include a hex key`);
    }
    normalizeHex(encoded, { fieldName: `${name} protobuf key` });
    return;
  }
  if (source.startsWith("file:")) {
    if (source.slice("file:".length).trim() === "") {
      throw new Error(`${name} must include a file path`);
    }
    return;
  }
  throw new Error(`${name} must use seed:, hex:, or file:`);
};
