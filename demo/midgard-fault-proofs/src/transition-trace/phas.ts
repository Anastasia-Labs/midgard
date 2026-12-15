import { Trie } from "@aiken-lang/merkle-patricia-forestry";
import * as SDK from "@al-ft/midgard-sdk/core";
import { Data } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { LedgerScratch } from "../ledger-store/scratch.js";
import { transitionTraceError } from "./errors.js";

export type KeyValuePhasEntry = {
  readonly key: Buffer;
  readonly value: Buffer;
};

export type KeyValuePhasRoot = {
  readonly root: string;
  readonly count: bigint;
  readonly entries: readonly KeyValuePhasEntry[];
};

export type CountedRoot = KeyValuePhasRoot & {
  readonly domain: SDK.RootDomain;
  readonly phasRoot: string;
};

const MIDGARD_EMPTY_ROOT = SDK.EMPTY_MERKLE_TREE_ROOT;
const NON_MEMBERSHIP_DUMMY_VALUE = Buffer.alloc(0);

const normalizeRoot = (root: Uint8Array | null | undefined): string => {
  if (root === null || root === undefined) {
    return MIDGARD_EMPTY_ROOT;
  }
  const hex = Buffer.from(root).toString("hex");
  return hex === "00".repeat(32) ? MIDGARD_EMPTY_ROOT : hex;
};

const compareBuffer = (left: Buffer, right: Buffer): number =>
  Buffer.compare(left, right);

export const canonicalizeKeyValuePhasEntries = (
  entries: readonly KeyValuePhasEntry[],
): readonly KeyValuePhasEntry[] => {
  const sorted = entries
    .map((entry) => ({
      key: Buffer.from(entry.key),
      value: Buffer.from(entry.value),
    }))
    .sort((left, right) => compareBuffer(left.key, right.key));
  for (let i = 1; i < sorted.length; i += 1) {
    if (sorted[i - 1]!.key.equals(sorted[i]!.key)) {
      throw transitionTraceError(
        "invalidPayloadEntries",
        `Cannot build PHAS root with duplicate key ${sorted[i]!.key.toString("hex")}`,
      );
    }
  }
  return sorted;
};

const trieFromEntries = async (
  entries: readonly KeyValuePhasEntry[],
): Promise<Trie> =>
  await Trie.fromList(
    entries.map((entry) => ({
      key: Buffer.from(entry.key),
      value: Buffer.from(entry.value),
    })),
  );

// A committed root's trie is a pure function of its entries array and is only
// ever read (`prove`), so one trie serves every opening taken from the same
// entries array (including ephemeral `CountedRoot` views). Keying by entries
// rather than by hash keeps a root whose entries do not open its hash failing
// via the `verifiedRoot !== root.root` check below.
const triesByEntries = new WeakMap<
  readonly KeyValuePhasEntry[],
  Promise<Trie>
>();

const trieForRoot = (root: KeyValuePhasRoot): Promise<Trie> => {
  const known = triesByEntries.get(root.entries);
  if (known !== undefined) return known;
  const built = trieFromEntries(root.entries);
  triesByEntries.set(root.entries, built);
  built.catch(() => {
    if (triesByEntries.get(root.entries) === built)
      triesByEntries.delete(root.entries);
  });
  return built;
};

export const keyValuePhasRootWithCount = async (
  entries: readonly KeyValuePhasEntry[],
  scratch?: LedgerScratch,
): Promise<KeyValuePhasRoot> => {
  const canonical = canonicalizeKeyValuePhasEntries(entries);
  if (canonical.length === 0) {
    return {
      root: MIDGARD_EMPTY_ROOT,
      count: 0n,
      entries: canonical,
    };
  }
  if (scratch !== undefined) {
    // Proof requests build the opening lazily and verify it against this root.
    const root = await LedgerScratch.root(scratch, canonical);
    if (root !== undefined)
      return { root, count: BigInt(canonical.length), entries: canonical };
  }
  const trie = await trieFromEntries(canonical);
  triesByEntries.set(canonical, Promise.resolve(trie));
  return {
    root: normalizeRoot(trie.hash),
    count: BigInt(canonical.length),
    entries: canonical,
  };
};

export const sdkProofFromCbor = (proofCbor: Uint8Array): SDK.Proof => {
  try {
    return Data.from(
      Buffer.from(proofCbor).toString("hex"),
      SDK.Proof as never,
    ) as SDK.Proof;
  } catch (cause) {
    throw transitionTraceError(
      "proofConstructionFailed",
      "Generated PHAS proof cannot be decoded as the SDK/Aiken proof schema.",
      cause,
    );
  }
};

const proveMember = async (root: KeyValuePhasRoot, key: Buffer) => {
  if (root.entries.length === 0) {
    throw transitionTraceError(
      "missingWitnessData",
      "Cannot build a PHAS membership proof for an empty tree.",
    );
  }
  const trie = await trieForRoot(root);
  const proof = await trie.prove(Buffer.from(key));
  const verifiedRoot = normalizeRoot(trie.hash);
  if (verifiedRoot !== root.root) {
    throw transitionTraceError(
      "proofConstructionFailed",
      `Generated PHAS membership proof does not open committed root: expected=${root.root},actual=${verifiedRoot}`,
    );
  }
  return proof;
};

// Evidence builders already have a committed leaf. Open only the disputed
// key, using the same trie that supplied the root. prove() rejects absence.
export const requireProof = async (
  root: KeyValuePhasRoot,
  key: Buffer,
  label: string,
): Promise<string> => {
  try {
    return (await proveMember(root, key)).toCBOR().toString("hex");
  } catch (cause) {
    throw new Error(`Cannot open ${label} membership proof.`, { cause });
  }
};

export const keyValuePhasProofCbor = async (
  root: KeyValuePhasRoot,
  key: Buffer,
  value: Buffer,
): Promise<Buffer> => {
  const proof = await proveMember(root, key);
  // Check the requested value against this authenticated path. Searching
  // every entry per opening makes replay quadratic in the block size.
  proof.setValue(value);
  if (normalizeRoot(proof.verify(true)) !== root.root) {
    throw transitionTraceError(
      "missingWitnessData",
      `Cannot build a PHAS membership proof for absent key/value ${key.toString(
        "hex",
      )}.`,
    );
  }
  return proof.toCBOR();
};

export const keyValuePhasProof = async (
  root: KeyValuePhasRoot,
  key: Buffer,
  value: Buffer,
): Promise<SDK.Proof> =>
  sdkProofFromCbor(await keyValuePhasProofCbor(root, key, value));

export const keyValuePhasNonMembershipProof = async (
  root: KeyValuePhasRoot,
  key: Buffer,
): Promise<SDK.Proof> => {
  const keyHex = key.toString("hex");
  if (root.entries.some((entry) => entry.key.equals(key))) {
    throw transitionTraceError(
      "missingWitnessData",
      `Cannot build a PHAS non-membership proof for present key ${keyHex}.`,
    );
  }
  // The insertion below is only a proof-construction device. Never mutate
  // the cached membership trie shared by other openings of this root.
  const trie = await trieFromEntries(root.entries);
  await trie.insert(Buffer.from(key), NON_MEMBERSHIP_DUMMY_VALUE);
  const proof = await trie.prove(Buffer.from(key));
  const verifiedRoot = normalizeRoot(proof.verify(false));
  if (verifiedRoot !== root.root) {
    throw transitionTraceError(
      "proofConstructionFailed",
      `Generated PHAS non-membership proof does not open committed root: expected=${root.root},actual=${verifiedRoot}`,
    );
  }
  return sdkProofFromCbor(proof.toCBOR());
};

export const commitCountedRoot = async ({
  domain,
  phasRoot,
  count,
}: {
  readonly domain: SDK.RootDomain;
  readonly phasRoot: string;
  readonly count: bigint;
}): Promise<string> =>
  await Effect.runPromise(
    SDK.commitCountedRootProgram({ domain, phasRoot, count }),
  );

export const buildCountedRoot = async (
  domain: SDK.RootDomain,
  entries: readonly KeyValuePhasEntry[],
  scratch?: LedgerScratch,
): Promise<CountedRoot> => {
  const phas = await keyValuePhasRootWithCount(entries, scratch);
  const root = await commitCountedRoot({
    domain,
    phasRoot: phas.root,
    count: phas.count,
  });
  return {
    ...phas,
    root,
    phasRoot: phas.root,
    domain,
  };
};
