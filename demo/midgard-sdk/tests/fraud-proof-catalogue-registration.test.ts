/**
 * A category's four-byte id is written into the computation-thread asset
 * name of every proof of that family, so every literal that names a family's
 * id must name the registered one.
 */
import { readdirSync, readFileSync } from "node:fs";
import { join, relative } from "node:path";
import { fileURLToPath } from "node:url";

import { describe, expect, it } from "vitest";

import {
  FRAUD_PROOF_CATALOGUE_CATEGORY_IDS,
  FRAUD_PROOF_CATALOGUE_CATEGORY_ORDER,
  FRAUD_PROOF_CATALOGUE_ID_BYTE_COUNT,
} from "../src/index.js";

const REPOSITORY_ROOT = fileURLToPath(new URL("../../../", import.meta.url));

/**
 * The reserved non-production category ids: every literal category id in
 * the repository that is deliberately not in the catalogue. The 2026-08-26
 * fan-out reserved test ids 0000000e-0000001b; all of them have since been
 * registered as production ids, so no test-only range remains. A new
 * test-only id is added here with its reason; an entry whose use is gone
 * fails the scan, so the list only shrinks unless someone argues an addition.
 */
const UNREGISTERED_CATEGORY_ID_USES: readonly {
  readonly path: string;
  readonly categoryId: string;
  readonly reason: string;
}[] = [
  {
    path: "demo/midgard-fault-proofs/tests/own-thread-cancel-plan.test.ts",
    categoryId: "ffffffff",
    reason:
      "deliberately unregistered; the test proves no cancel is planned for a thread whose catalogue id names no family",
  },
  {
    path: "demo/mg-sequencer/tests/inspect-contracts.test.ts",
    categoryId: "ffffffff",
    reason:
      "deliberately non-canonical; the test proves contract inspection refuses a catalogue that carries it",
  },
];

type CategoryIdUse = {
  readonly path: string;
  readonly line: number;
  readonly name: string;
  readonly categoryId: string;
  /** The family the identifier or the defining source directory names. */
  readonly family: string | undefined;
};

const SKIPPED_DIRECTORIES = new Set([
  "node_modules",
  "dist",
  "build",
  "coverage",
  "vendor",
  "patches",
]);

const sourceFiles = (directory: string): string[] =>
  readdirSync(directory, { withFileTypes: true }).flatMap((entry) => {
    if (entry.name.startsWith(".") || SKIPPED_DIRECTORIES.has(entry.name)) {
      return [];
    }
    const path = join(directory, entry.name);
    if (entry.isDirectory()) return sourceFiles(path);
    return /\.(?:ts|mts|cts|js|mjs|cjs|hs)$/u.test(entry.name) ? [path] : [];
  });

// A TypeScript identifier ending in `categoryId`/`CATEGORY_ID`, or any
// `..._ID`, then within one expression a quoted eight-hex literal. A Haskell
// identifier containing `CategoryId`/`Category` bound to a 4-byte `BS.pack`,
// `\x..` escape string, or `phexByteStr "........"` literal.
const TYPESCRIPT_USE =
  /\b(\w*(?:categoryId|CategoryId|CATEGORY_ID|_ID))\b[^"'`;,]{0,80}["'`]([0-9a-f]{8})["'`]/gu;
const HASKELL_BS_PACK_USE =
  /\b(\w*Category(?:Id)?)\s*=\s*BS\.pack\s*\[\s*(0x[0-9a-f]+|\d+)\s*,\s*(0x[0-9a-f]+|\d+)\s*,\s*(0x[0-9a-f]+|\d+)\s*,\s*(0x[0-9a-f]+|\d+)\s*\]/gu;
const HASKELL_HEX_ESCAPE_USE =
  /\b(\w*Category(?:Id)?)\s*=\s*"\\x([0-9a-f]{2})\\x([0-9a-f]{2})\\x([0-9a-f]{2})\\x([0-9a-f]{2})"/gu;
const HASKELL_PHEX_USE =
  /\b(\w*Category(?:Id)?)\s*=\s*phexByteStr\s+"([0-9a-f]{8})"/gu;

const byteHex = (token: string): string =>
  Number.parseInt(token, token.startsWith("0x") ? 16 : 10)
    .toString(16)
    .padStart(2, "0");

const familyKey = (name: string): string =>
  name.replace(/[-_]/gu, "").toLowerCase();

const FAMILY_BY_KEY = new Map<string, string>(
  FRAUD_PROOF_CATALOGUE_CATEGORY_ORDER.map((name) => [familyKey(name), name]),
);

const familyByKeyOrUniquePrefix = (key: string): string | undefined => {
  if (key === "") return undefined;
  const exact = FAMILY_BY_KEY.get(key);
  if (exact !== undefined) return exact;
  const prefixed = [...FAMILY_BY_KEY].filter(([candidate]) =>
    candidate.startsWith(key),
  );
  return prefixed.length === 1 ? prefixed[0][1] : undefined;
};

/**
 * `<family>[_fraud|_test|_proposed]*[_category]_id[_v1]` names its family;
 * a bare `categoryId`/`fraud_category_id` names none.
 */
const familyNamedBy = (identifier: string): string | undefined => {
  const tokens = identifier
    .replace(/([a-z0-9])([A-Z])/gu, "$1_$2")
    .toLowerCase()
    .split("_")
    .filter((token) => token !== "");
  if (tokens.at(-1) === "v1") tokens.pop();
  if (tokens.at(-1) === "id") {
    tokens.pop();
    if (tokens.at(-1) === "category") tokens.pop();
  } else if (tokens.at(-1) === "category") {
    tokens.pop();
  } else {
    return undefined;
  }
  while (["fraud", "test", "proposed"].includes(tokens.at(-1) ?? "")) {
    tokens.pop();
  }
  return familyByKeyOrUniquePrefix(tokens.join(""));
};

/**
 * Non-test source inside one family's directory defines that family, so a
 * generic `categoryId` there is that family's id. Tests are excluded: they
 * reuse other families' ids on purpose.
 */
const familyOwningSource = (path: string): string | undefined => {
  const directory =
    /^demo\/midgard-fault-proofs\/src\/([a-z0-9-]+)\//u.exec(path)?.[1] ??
    /^demo\/midgard-sdk\/src\/fraud-proof\/([a-z0-9-]+)\.ts$/u.exec(
      path,
    )?.[1] ??
    /^onchain\/plutarch\/src\/Midgard\/FaultProof\/([A-Za-z0-9]+)(?:\/|\.hs$)/u.exec(
      path,
    )?.[1];
  return directory === undefined
    ? undefined
    : FAMILY_BY_KEY.get(familyKey(directory));
};

const scanHaskellMatches = (
  text: string,
): {
  readonly index: number;
  readonly name: string;
  readonly categoryId: string;
}[] => [
  ...[...text.matchAll(HASKELL_BS_PACK_USE)].map((match) => ({
    index: match.index,
    name: match[1]!,
    categoryId: `${byteHex(match[2]!)}${byteHex(match[3]!)}${byteHex(match[4]!)}${byteHex(match[5]!)}`,
  })),
  ...[...text.matchAll(HASKELL_HEX_ESCAPE_USE)].map((match) => ({
    index: match.index,
    name: match[1]!,
    categoryId: `${match[2]!}${match[3]!}${match[4]!}${match[5]!}`,
  })),
  ...[...text.matchAll(HASKELL_PHEX_USE)].map((match) => ({
    index: match.index,
    name: match[1]!,
    categoryId: match[2]!,
  })),
];

const scanCategoryIdUses = (): CategoryIdUse[] => {
  const roots = [
    ...readdirSync(join(REPOSITORY_ROOT, "demo"), { withFileTypes: true })
      .filter(
        (entry) =>
          entry.isDirectory() &&
          !entry.name.startsWith(".") &&
          !SKIPPED_DIRECTORIES.has(entry.name),
      )
      .map((entry) => join(REPOSITORY_ROOT, "demo", entry.name)),
    join(REPOSITORY_ROOT, "onchain/plutarch/src"),
  ];
  // This file names the reserved ids itself, as data.
  const self = fileURLToPath(import.meta.url);
  return roots
    .flatMap(sourceFiles)
    .filter((file) => file !== self)
    .flatMap((file) => {
      const path = relative(REPOSITORY_ROOT, file).split("\\").join("/");
      const text = readFileSync(file, "utf8");
      const matches = file.endsWith(".hs")
        ? scanHaskellMatches(text)
        : [...text.matchAll(TYPESCRIPT_USE)].map((match) => ({
            index: match.index,
            name: match[1]!,
            categoryId: match[2]!,
          }));
      return matches.flatMap(({ index, name, categoryId }): CategoryIdUse[] => {
        const namedFamily = familyNamedBy(name);
        // A `..._ID` that neither says "category" nor names a family is some
        // other identifier (a policy id, a key id), not a category id.
        if (namedFamily === undefined && !/category/iu.test(name)) return [];
        return [
          {
            path,
            line: text.slice(0, index).split("\n").length,
            name,
            categoryId,
            family: namedFamily ?? familyOwningSource(path),
          },
        ];
      });
    });
};

const describeUse = (use: CategoryIdUse): string =>
  `${use.path}:${use.line.toString()} ${use.name} = ${use.categoryId}`;

describe("production fraud-proof catalogue registration", () => {
  it("keeps the id map total, sparse-safe and collision-free", () => {
    // Identity is carried by the map, never by array position, so the map
    // must cover the order exactly, ids must be the declared width, and no two
    // families may share one.
    expect(Object.keys(FRAUD_PROOF_CATALOGUE_CATEGORY_IDS).sort()).toEqual(
      [...FRAUD_PROOF_CATALOGUE_CATEGORY_ORDER].sort(),
    );
    const ids = FRAUD_PROOF_CATALOGUE_CATEGORY_ORDER.map(
      (name) => FRAUD_PROOF_CATALOGUE_CATEGORY_IDS[name],
    );
    const width = FRAUD_PROOF_CATALOGUE_ID_BYTE_COUNT * 2;
    const malformed = ids.filter(
      (id) => !new RegExp(`^[0-9a-f]{${width.toString()}}$`, "u").test(id),
    );
    expect(malformed).toEqual([]);
    const seen = new Map<string, string[]>();
    FRAUD_PROOF_CATALOGUE_CATEGORY_ORDER.forEach((name) => {
      const id = FRAUD_PROOF_CATALOGUE_CATEGORY_IDS[name];
      seen.set(id, [...(seen.get(id) ?? []), name]);
    });
    expect([...seen.entries()].filter(([, names]) => names.length > 1)).toEqual(
      [],
    );
  });

  describe("every category id written in the repository", () => {
    const uses = scanCategoryIdUses();
    const registeredFamilyById = new Map<string, string>(
      FRAUD_PROOF_CATALOGUE_CATEGORY_ORDER.map((name) => [
        FRAUD_PROOF_CATALOGUE_CATEGORY_IDS[name],
        name,
      ]),
    );

    it("sees the on-chain and off-chain id constants it is meant to check", () => {
      // These concrete on-chain/off-chain sentinels guard both source roots
      // and matching syntaxes. Family constructors may instead use the central
      // registry, so their number of literal IDs is not a protocol invariant.
      expect(
        uses.find(
          (use) =>
            use.path ===
              "onchain/plutarch/src/Midgard/FaultProof/FabricatedEvents.hs" &&
            use.name === "fabricatedDepositCategoryId",
        ),
      ).toMatchObject({
        categoryId: FRAUD_PROOF_CATALOGUE_CATEGORY_IDS.fabricatedDeposit,
        family: "fabricatedDeposit",
      });
      expect(
        uses.find((use) =>
          use.path.startsWith(
            "demo/midgard-fault-proofs/src/withdrawal-mistag/",
          ),
        ),
      ).toMatchObject({ family: "withdrawalMistag" });
    });

    it("is registered in the catalogue or reserved with a reason", () => {
      // Compared as sets: the scan follows directory order, which a package
      // rename changes without changing which ids are written.
      const sorted = (
        entries: readonly { path: string; categoryId: string }[],
      ) =>
        entries
          .map(({ path, categoryId }) => `${path} ${categoryId}`)
          .sort((a, b) => (a < b ? -1 : a > b ? 1 : 0));
      expect(
        sorted(uses.filter((use) => !registeredFamilyById.has(use.categoryId))),
      ).toEqual(sorted(UNREGISTERED_CATEGORY_ID_USES));
    });

    it("is the id of the family its name or defining directory names", () => {
      // Deliberately no "registered id no longer used" check: most families
      // reach their id only through FRAUD_PROOF_CATALOGUE_CATEGORY_IDS, which
      // no literal scan sees, and the typed FAMILY_APPLICATION_REGISTRY
      // already refuses an omitted category.
      const misattributed = uses
        .filter(
          (use) =>
            use.family !== undefined &&
            registeredFamilyById.get(use.categoryId) !== use.family,
        )
        .map(
          (use) =>
            `${describeUse(use)}, but ${use.family ?? ""} is ${
              FRAUD_PROOF_CATALOGUE_CATEGORY_IDS[
                use.family as keyof typeof FRAUD_PROOF_CATALOGUE_CATEGORY_IDS
              ]
            }`,
        );
      expect(misattributed).toEqual([]);
    });
  });
});
