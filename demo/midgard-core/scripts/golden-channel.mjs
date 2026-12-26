/**
 * Shared plumbing for checked JSON golden-vector fixture generators.
 *
 * Every generator supports the same `--check` contract: bare invocation
 * regenerates the checked-in JSON fixture; `--check` asserts the checked-in
 * file matches byte-for-byte without writing.
 */

import { mkdirSync, readFileSync, writeFileSync } from "node:fs";
import { dirname, relative } from "node:path";

/** Bytes as lowercase hex — the only spelling any fixture in this package uses. */
export const hex = (value) => Buffer.from(value).toString("hex");

/** The inverse: a hex string as bytes. */
export const bytes = (hexValue) => Buffer.from(hexValue, "hex");

/**
 * The one argument every channel generator takes. `--check` asserts the
 * checked-in artifacts are exactly what the producer emits today; bare
 * regenerates them.
 */
export const parseGoldenChannelArguments = (usage) => {
  const commandArguments = process.argv.slice(2);
  if (
    commandArguments.length > 1 ||
    (commandArguments.length === 1 && commandArguments[0] !== "--check")
  ) {
    console.error(usage);
    process.exit(2);
  }
  return { checkOnly: commandArguments.length === 1 };
};

/**
 * The emission half of the `--check` contract, bound once per run.
 *
 * Under `--check` a missing or differing artifact throws — it is never
 * repaired.
 */
export const goldenChannelEmitter =
  ({ repositoryRoot, checkOnly }) =>
  (target, expected) => {
    const relativePath = relative(repositoryRoot, target);
    if (checkOnly) {
      let actual;
      try {
        actual = readFileSync(target, "utf8");
      } catch {
        throw new Error(`missing generated artifact: ${relativePath}`);
      }
      if (actual !== expected) {
        throw new Error(`stale generated artifact: ${relativePath}`);
      }
      console.log(`checked ${relativePath}`);
      return;
    }
    mkdirSync(dirname(target), { recursive: true });
    writeFileSync(target, expected, "utf8");
    console.log(`wrote ${relativePath}`);
  };

/**
 * A JSON fixture as text with one vector per line: each top-level entry on
 * its own line, and an array or object under it spread one element or entry
 * per line, each written compactly.
 */
export const vectorsJson = (fixture) => {
  const line = (value) => JSON.stringify(value);
  const spread = (value, indent) => {
    const inner = `${indent}  `;
    if (Array.isArray(value)) {
      return value.length === 0
        ? "[]"
        : `[\n${value.map((element) => `${inner}${line(element)}`).join(",\n")}\n${indent}]`;
    }
    if (value !== null && typeof value === "object") {
      const entries = Object.entries(value);
      return entries.length === 0
        ? "{}"
        : `{\n${entries.map(([key, entry]) => `${inner}${line(key)}: ${line(entry)}`).join(",\n")}\n${indent}}`;
    }
    return line(value);
  };
  if (Array.isArray(fixture)) return `${spread(fixture, "")}\n`;
  const entries = Object.entries(fixture).map(
    ([key, value]) => `  ${line(key)}: ${spread(value, "  ")}`,
  );
  return `{\n${entries.join(",\n")}\n}\n`;
};
