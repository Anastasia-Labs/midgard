/** Purpose fields shared by the integrity-hash and unused-witness cases.
 * The integrity hash is outside the measured fields. */
import {
  encodeMidgardSpendInputItem,
  encodeMidgardTxOutput,
  hashMidgardVersionedScript,
  MIDGARD_CONSENSUS_LIMITS,
  type MidgardVersionedScript,
} from "@al-ft/midgard-core";
import { computeHash32 } from "@al-ft/midgard-core/codec";

import type { LedgerEntry } from "../../src/ledger-at.js";
import { KEY_LOCKED, pathStarts } from "./deep-ledger-trie.js";
import { largest } from "./largest-fitting.js";
import { scriptAddress } from "./missing-redeemer-emulator.purposes.js";
import {
  buildIntegritySubject,
  expectedHash,
  type IntegritySubjectShape,
  nativeScript,
  plutusScript,
  WRONG_HASH,
} from "./script-integrity-hash-mismatch-emulator.subject.js";
import {
  CLUSTER_DIGITS,
  groundNatives,
  groundOutRef,
  leavesAt,
  LEDGER_CLUSTER,
} from "./unused-script-witness-emulator.deep.js";

export const FIELD_CAP =
  MIDGARD_CONSENSUS_LIMITS.maxTransactionAggregateFieldBytes;

export type PurposeDimensions = {
  readonly spends: number;
  readonly outputs: number;
  readonly observers: number;
  readonly mints: number;
};

export const SPENT = plutusScript(1);
export const RECEIVED = plutusScript(2);

export const shapeOf = (
  { spends, outputs, observers, mints }: PurposeDimensions,
  integrity: IntegritySubjectShape["integrity"] = expectedHash("PlutusV3"),
  witnesses: readonly MidgardVersionedScript[] = [SPENT, RECEIVED],
): IntegritySubjectShape => ({
  spend: Array.from({ length: spends }, (_, index) => ({
    outRef: encodeMidgardSpendInputItem({
      txId: Buffer.alloc(32, 0x41),
      outputIndex: index,
    }),
    output: encodeMidgardTxOutput({
      address: scriptAddress(SPENT),
      value: { lovelace: 5_000_000n, assets: new Map() },
    }),
  })),
  spendRedeemers: Array.from({ length: spends }, (_, index) => BigInt(index)),
  receives: Array.from({ length: outputs }, () => ({
    script: witnesses[1]!,
    witness: false,
    redeemer: true,
  })),
  observers: Array.from({ length: observers }, (_, index) => ({
    script: nativeScript(BigInt(1_000_000 + index)),
    redeemer: false,
  })),
  mints: Array.from({ length: mints }, (_, index) => ({
    script: nativeScript(BigInt(index)),
    redeemer: false,
  })),
  witnesses,
  integrity,
});

export const fieldBytes = (shape: IntegritySubjectShape) => {
  const tx = buildIntegritySubject(shape);
  return {
    spends: tx.body.spendInputsPreimageCbor.length,
    outputs: tx.body.outputsPreimageCbor.length,
    observers: tx.body.requiredObserversPreimageCbor.length,
    mints: tx.body.mintPreimageCbor.length,
    witnesses: tx.witnessSet.scriptTxWitsPreimageCbor.length,
    redeemers: tx.witnessSet.redeemerTxWitsPreimageCbor.length,
  };
};

export const ONE: PurposeDimensions = {
  spends: 1,
  outputs: 1,
  observers: 1,
  mints: 1,
};

let cachedMaximumShape: PurposeDimensions | undefined;

export const maximumShape = (): PurposeDimensions => {
  if (cachedMaximumShape !== undefined) return cachedMaximumShape;
  const fill = (key: keyof PurposeDimensions) =>
    largest(
      1,
      FIELD_CAP,
      (value) =>
        fieldBytes(shapeOf({ ...ONE, [key]: value }, WRONG_HASH))[key] <=
        FIELD_CAP,
    );
  cachedMaximumShape = Object.freeze({
    spends: fill("spends"),
    outputs: fill("outputs"),
    observers: fill("observers"),
    mints: fill("mints"),
  });
  return cachedMaximumShape;
};

export const deepPurposeShape = (
  dimensions: PurposeDimensions,
  integrity: IntegritySubjectShape["integrity"],
  extraWitnesses = 0,
) => {
  const base = shapeOf(dimensions, integrity);
  const sourceCluster = computeHash32(
    Buffer.from(hashMidgardVersionedScript(SPENT), "hex"),
  )
    .toString("hex")
    .slice(0, CLUSTER_DIGITS);
  const inSourceCluster = (hash: Buffer) => pathStarts(hash, sourceCluster);
  let seed = 2;
  while (
    !inSourceCluster(
      Buffer.from(hashMidgardVersionedScript(plutusScript(seed)), "hex"),
    )
  )
    seed += 1;
  const received = plutusScript(seed);
  const purposes = groundNatives(
    dimensions.observers + dimensions.mints + extraWitnesses,
    1 << 24,
    inSourceCluster,
  );
  let next = purposes.next;
  const sourcePadding = Array.from({ length: CLUSTER_DIGITS }, (_, depth) => {
    const ground = groundNatives(1, next, (hash) =>
      leavesAt(hash, sourceCluster, depth),
    );
    next = ground.next;
    return ground.scripts[0]!;
  });
  const ledgerPadding: LedgerEntry[] = Array.from(
    { length: CLUSTER_DIGITS },
    (_, depth) => ({
      outRef: groundOutRef(0, 0x50 + depth, (key) =>
        leavesAt(key, LEDGER_CLUSTER, depth),
      ),
      output: KEY_LOCKED,
    }),
  );
  const shape: IntegritySubjectShape = {
    ...base,
    spend: (base.spend ?? []).map((entry, index) => ({
      ...entry,
      outRef: groundOutRef(index, 0x41, (key) =>
        pathStarts(key, LEDGER_CLUSTER),
      ),
    })),
    padding: ledgerPadding,
    receives: (base.receives ?? []).map((entry) => ({
      ...entry,
      script: received,
    })),
    observers: purposes.scripts
      .slice(0, dimensions.observers)
      .map((script) => ({ script, redeemer: false })),
    mints: purposes.scripts
      .slice(dimensions.observers, dimensions.observers + dimensions.mints)
      .map((script) => ({ script, redeemer: false })),
    witnesses: [SPENT, received, ...sourcePadding],
  };
  return {
    shape,
    received,
    extra: purposes.scripts.slice(dimensions.observers + dimensions.mints),
  };
};
