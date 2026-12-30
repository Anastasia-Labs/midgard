/** Shared consensus-maximum shape helpers for `unusedScriptWitness` emulator
 * tests, with `maximumShape()` memoized once per worker. */
import {
  encodeMidgardSpendInputItem,
  encodeMidgardTxOutput,
  hashMidgardVersionedScript,
  MIDGARD_CONSENSUS_LIMITS,
  type MidgardVersionedScript,
} from "@al-ft/midgard-core";
import { computeHash32 } from "@al-ft/midgard-core/codec";

import type { LedgerEntry } from "../../src/ledger-at.js";
import { prepareUnusedScriptWitnessProof } from "../../src/unused-script-witness/prover.js";
import { UNUSED_SCRIPT_WITNESS_DIRECT_WALK } from "../../src/unused-script-witness/workflow.js";
import { KEY_LOCKED, pathStarts } from "./deep-ledger-trie.js";
import {
  driveDirectWalkThread,
  makeDirectWalkHarness,
  publishDirectWalkRoles,
} from "./direct-walk-emulator.js";
import { scriptAddress } from "./missing-redeemer-emulator.purposes.js";
import {
  buildIntegritySubject,
  expectedHash,
  type IntegritySubjectShape,
  nativeScript,
  plutusScript,
  setupIntegrityScenario,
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

export type UnusedWitnessDimensions = {
  readonly spends: number;
  readonly outputs: number;
  readonly observers: number;
  readonly mints: number;
};

export const SPENT = plutusScript(1);
export const RECEIVED = plutusScript(2);

export const shapeOf = (
  { spends, outputs, observers, mints }: UnusedWitnessDimensions,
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
  integrity: expectedHash("PlutusV3"),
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

export const witnessCount = (shape: IntegritySubjectShape) =>
  (shape.observers ?? []).length +
  (shape.mints ?? []).length +
  (shape.witnesses ?? []).length;

const ONE: UnusedWitnessDimensions = {
  spends: 1,
  outputs: 1,
  observers: 1,
  mints: 1,
};

let cachedMaximumShape: UnusedWitnessDimensions | undefined;

export const maximumShape = (): UnusedWitnessDimensions => {
  if (cachedMaximumShape !== undefined) return cachedMaximumShape;
  const fill = (key: keyof UnusedWitnessDimensions) =>
    largest(
      1,
      FIELD_CAP,
      (value) =>
        fieldBytes(shapeOf({ ...ONE, [key]: value }))[key] <= FIELD_CAP,
    );
  cachedMaximumShape = Object.freeze({
    spends: fill("spends"),
    outputs: fill("outputs"),
    observers: fill("observers"),
    mints: fill("mints"),
  });
  return cachedMaximumShape;
};

export const FILLER_SLOT = 1 << 30;
const fillers = (count: number) =>
  Array.from({ length: count }, (_, index) =>
    nativeScript(BigInt(FILLER_SLOT + index)),
  );

export const fillWitnesses = (
  shape: IntegritySubjectShape,
  extra: readonly MidgardVersionedScript[],
): IntegritySubjectShape => {
  const withFillers = (count: number): IntegritySubjectShape => ({
    ...shape,
    witnesses: [...(shape.witnesses ?? []), ...fillers(count), ...extra],
  });
  return withFillers(
    largest(
      0,
      FIELD_CAP,
      (count) => fieldBytes(withFillers(count)).witnesses <= FIELD_CAP,
    ),
  );
};

export const honestMaximum = (dimensions: UnusedWitnessDimensions) => {
  const received = (bytes: number): MidgardVersionedScript => ({
    language: "PlutusV3",
    scriptBytes: Buffer.alloc(bytes, 0x5b),
  });
  const size = largest(
    2,
    FIELD_CAP,
    (bytes) =>
      fieldBytes(shapeOf(dimensions, [SPENT, received(bytes)])).witnesses <=
      FIELD_CAP,
  );
  return shapeOf(dimensions, [SPENT, received(size)]);
};

export const withUnused = (bytes: number) =>
  shapeOf(ONE, [
    SPENT,
    RECEIVED,
    { language: "PlutusV3", scriptBytes: Buffer.alloc(bytes, 0x5c) },
  ]);

export const deepShapeOf = (dimensions: UnusedWitnessDimensions) => {
  const base = shapeOf(dimensions);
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
    dimensions.observers + dimensions.mints + 1,
    1 << 24,
    inSourceCluster,
  );
  const audited = purposes.scripts.at(-1)!;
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
  const shape = fillWitnesses(
    {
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
        .slice(dimensions.observers, -1)
        .map((script) => ({ script, redeemer: false })),
      witnesses: [SPENT, received, ...sourcePadding],
    },
    [audited],
  );
  return { shape, audited, received };
};

export const driveUnusedWitnessMaxShape = async (
  shape: IntegritySubjectShape,
  scriptIndex: bigint,
) => {
  const walk = UNUSED_SCRIPT_WITNESS_DIRECT_WALK;
  const harness = await makeDirectWalkHarness(walk);
  const references = await publishDirectWalkRoles(harness, walk);
  const scenario = await setupIntegrityScenario({
    harness,
    shape,
    source: { kind: "normal" },
  });
  const run = await driveDirectWalkThread({
    walk,
    prepare: (input) =>
      prepareUnusedScriptWitnessProof({ ...input, scriptIndex }),
    harness,
    scenario,
    references,
  });
  return { harness, scenario, run };
};
