/** Shared consensus-maximum shape helpers for `scriptIntegrityHashMismatch`
 * emulator tests, with `maximumShape()` memoized once per worker. */
import {
  encodeMidgardSpendInputItem,
  encodeMidgardTxOutput,
  hashMidgardVersionedScript,
  MIDGARD_CONSENSUS_LIMITS,
} from "@al-ft/midgard-core";
import { computeHash32 } from "@al-ft/midgard-core/codec";

import type { LedgerEntry } from "../../src/ledger-at.js";
import { prepareScriptIntegrityHashMismatchProof } from "../../src/script-integrity-hash-mismatch/prover.js";
import { SCRIPT_INTEGRITY_HASH_MISMATCH_DIRECT_WALK } from "../../src/script-integrity-hash-mismatch/workflow.js";
import { KEY_LOCKED, pathStarts } from "./deep-ledger-trie.js";
import {
  driveDirectWalkThread,
  makeDirectWalkHarness,
  publishDirectWalkRoles,
  type StepMeasurement,
} from "./direct-walk-emulator.js";
import { scriptAddress } from "./missing-redeemer-emulator.purposes.js";
import {
  buildIntegritySubject,
  type IntegritySubjectShape,
  nativeScript,
  plutusScript,
  setupIntegrityScenario,
  WRONG_HASH,
} from "./script-integrity-hash-mismatch-emulator.subject.js";
import {
  CLUSTER_DIGITS,
  groundNatives,
  groundOutRef,
  largest,
  leavesAt,
  LEDGER_CLUSTER,
} from "./unused-script-witness-emulator.deep.js";

export const FIELD_CAP =
  MIDGARD_CONSENSUS_LIMITS.maxTransactionAggregateFieldBytes;

export type IntegrityDimensions = {
  readonly spends: number;
  readonly outputs: number;
  readonly observers: number;
  readonly mints: number;
};

export const SPENT = plutusScript(1);
export const RECEIVED = plutusScript(2);

export const shapeOf = (
  { spends, outputs, observers, mints }: IntegrityDimensions,
  integrity: IntegritySubjectShape["integrity"],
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
    script: RECEIVED,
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
  witnesses: [SPENT, RECEIVED],
  integrity,
});

export const fieldBytes = (dimensions: IntegrityDimensions) => {
  const tx = buildIntegritySubject(shapeOf(dimensions, WRONG_HASH));
  return {
    spends: tx.body.spendInputsPreimageCbor.length,
    outputs: tx.body.outputsPreimageCbor.length,
    observers: tx.body.requiredObserversPreimageCbor.length,
    mints: tx.body.mintPreimageCbor.length,
    witnesses: tx.witnessSet.scriptTxWitsPreimageCbor.length,
    redeemers: tx.witnessSet.redeemerTxWitsPreimageCbor.length,
  };
};

const ONE: IntegrityDimensions = {
  spends: 1,
  outputs: 1,
  observers: 1,
  mints: 1,
};

let cachedMaximumShape: IntegrityDimensions | undefined;

/** Each purpose field filled to its own cap (memoized once per process). */
export const maximumShape = (): IntegrityDimensions => {
  if (cachedMaximumShape !== undefined) return cachedMaximumShape;
  const fill = (key: keyof IntegrityDimensions) =>
    largest(
      1,
      FIELD_CAP,
      (value) => fieldBytes({ ...ONE, [key]: value })[key] <= FIELD_CAP,
    );
  cachedMaximumShape = Object.freeze({
    spends: fill("spends"),
    outputs: fill("outputs"),
    observers: fill("observers"),
    mints: fill("mints"),
  });
  return cachedMaximumShape;
};

export const deepShapeOf = (
  dimensions: IntegrityDimensions,
  integrity: IntegritySubjectShape["integrity"],
): IntegritySubjectShape => {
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
    dimensions.observers + dimensions.mints,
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
  return {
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
      .slice(dimensions.observers)
      .map((script) => ({ script, redeemer: false })),
    witnesses: [SPENT, received, ...sourcePadding],
  };
};

export const pageSizes = (steps: readonly StepMeasurement[], prefix: string) =>
  steps.flatMap(({ label }) => {
    const match = label.endsWith(")") && label.startsWith(`${prefix} `);
    return match ? [Number(label.slice(label.lastIndexOf("(") + 1, -1))] : [];
  });

export const driveIntegrityMaxShape = async (shape: IntegritySubjectShape) => {
  const walk = SCRIPT_INTEGRITY_HASH_MISMATCH_DIRECT_WALK;
  const harness = await makeDirectWalkHarness(walk);
  const references = await publishDirectWalkRoles(harness, walk);
  const scenario = await setupIntegrityScenario({
    harness,
    shape,
    source: { kind: "normal" },
  });
  const run = await driveDirectWalkThread({
    walk,
    prepare: prepareScriptIntegrityHashMismatchProof,
    harness,
    scenario,
    references,
  });
  return { harness, scenario, run };
};
