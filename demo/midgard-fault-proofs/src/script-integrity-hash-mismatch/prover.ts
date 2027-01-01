/** Plans a whole `scriptIntegrityHashMismatch` proof from the bound source
 * and predicts its conviction before any transaction is spent. An honest leaf
 * is refused.
 *
 * The expected hash is computed from the language set of every execution the
 * transaction makes and from the committed redeemer witness hash. An accepted
 * leaf, normal or forced, convicts on a mismatch. A rejection recording this
 * reason convicts when there is no mismatch; a rejection recording another
 * reason convicts when there is a mismatch and that reason ranks after the
 * script-integrity phase. */
import { decodeMidgardNativeTxWitnessSetCompact } from "@al-ft/midgard-core";
import * as SDK from "@al-ft/midgard-sdk/fraud-proof";
import { Data } from "@lucid-evolution/lucid";

import {
  type AllPurposesWalk,
  type AllPurposesWalkBatch,
  allPurposesWalkTransitions,
  isAllPurposesPagedRole,
} from "../direct-purpose-family/all-purposes-walk.js";
import { ALL_PURPOSES_FIELDS } from "../direct-purpose-family/all-purposes-walk.support.js";
import {
  directPurposeFieldPlans,
  type DirectPurposeTransition,
} from "../direct-purpose-family/custody.js";
import type {
  DirectPurposeContracts,
  DirectPurposeFamily,
  DirectPurposeRole,
} from "../direct-purpose-family/family.js";
import {
  type DirectPurposePaging,
  withDirectPurposeWalkPages,
} from "../direct-purpose-family/paging.js";
import {
  directPurposeInputDescriptorsPresent,
  purposeScriptHashes,
  witnessesDecode,
} from "../direct-purpose-family/script-purposes.js";
import {
  directPurposeBindTransitions,
  type DirectPurposeSourceEvidence,
  directPurposeSourceTransitions,
} from "../direct-purpose-family/source-walk.js";
import type { DirectScriptMaterial } from "../direct-script-derivation/material.js";
import { buildDirectSourceIndexEvidence } from "../direct-script-derivation/source-index.js";
import {
  SCRIPT_INTEGRITY_HASH_MISMATCH_CATEGORY_LABEL,
  SCRIPT_INTEGRITY_HASH_MISMATCH_FAMILY,
  scriptIntegrityHashMismatchContractRoles,
} from "./contracts.js";

export class ScriptIntegrityHashMismatchHonestLeaf extends Error {
  constructor(message: string) {
    super(`${SCRIPT_INTEGRITY_HASH_MISMATCH_CATEGORY_LABEL}: ${message}`);
    this.name = "ScriptIntegrityHashMismatchHonestLeaf";
  }
}

/** The transaction's committed script integrity hash and the one its
 * executions require, from the committed redeemer witness hash of the witness
 * set the bound compact commits to. */
export const scriptIntegrityHashMismatchVerdict = (
  material: DirectScriptMaterial,
  languageBitmap: bigint,
) => {
  const committed = Buffer.from(
    material.material.compact.transactionBody.scriptIntegrityHash,
  ).toString("hex");
  const expected = SDK.allPurposesExpectedScriptIntegrityHash(
    decodeMidgardNativeTxWitnessSetCompact(
      material.material.proofSource.witnessSetCompactCbor,
    ).redeemerTxWitsHash,
    languageBitmap,
  );
  const mismatch = committed !== expected;
  return {
    committed,
    expected,
    mismatch,
    convicts: SDK.scriptIntegrityHashMismatchConvicts(
      material.bound.subject,
      material.bound.network_order_context,
      mismatch,
    ),
  };
};

/** The family as the kit's terminal submits it for `material`: the completed
 * walk's language set convicts against the committed hash, and the finalize
 * carries the witness set the bound compact commits to. */
export const scriptIntegrityHashMismatchTerminalFamily = (
  material: DirectScriptMaterial,
): DirectPurposeFamily<SDK.DirectAllPurposesState> => ({
  ...SCRIPT_INTEGRITY_HASH_MISMATCH_FAMILY,
  verdict: {
    schema: SDK.DirectAllPurposesDatum,
    convicts: (state) =>
      scriptIntegrityHashMismatchVerdict(material, state.facts.language_bitmap)
        .convicts,
    finalize: (indices) =>
      Data.to(
        {
          Continue: [
            {
              ...indices,
              witness_set_compact_cbor:
                material.material.proofSource.witnessSetCompactCbor.toString(
                  "hex",
                ),
            },
          ],
        },
        SDK.ScriptIntegrityHashMismatchFinalizeRedeemer,
      ),
  },
});

/** The walk's language bitmap from the selected sources; `null` when a
 * purpose's script has no source, so no walk completes. */
const walkedLanguageBitmap = (
  material: DirectScriptMaterial,
  evidence: DirectPurposeSourceEvidence,
): bigint | null => {
  const hashes = purposeScriptHashes(material);
  if (hashes === null) return null;
  const executions: SDK.DirectAllPurposesExecution[] = [];
  for (const scriptHash of hashes) {
    const selected = evidence.selected.get(scriptHash);
    if (selected === undefined) return null;
    executions.push({
      scriptHash,
      languageTag: selected.descriptor.language_tag,
    });
  }
  return SDK.allPurposesFacts(executions).language_bitmap;
};

export type ScriptIntegrityHashMismatchProofPlan = {
  readonly evidence: DirectPurposeSourceEvidence;
  readonly plan: ReturnType<typeof directPurposeFieldPlans>;
  /** Every custody transition from `bindEvent` to the terminal's input. */
  readonly transitions: readonly DirectPurposeTransition[];
  /** The completed walk the terminal reads. */
  readonly final: SDK.DirectAllPurposesState;
  /** The all-purposes walk, paged from any thread datum it holds. */
  readonly walk: AllPurposesWalk;
  readonly committed: string;
  readonly expected: string;
  readonly mismatch: boolean;
  readonly convicts: boolean;
};

export const prepareScriptIntegrityHashMismatchProof = async ({
  material,
  contracts,
  prover,
  batch,
}: {
  readonly material: DirectScriptMaterial;
  readonly contracts: DirectPurposeContracts;
  readonly prover: string;
  readonly batch?: AllPurposesWalkBatch;
}): Promise<ScriptIntegrityHashMismatchProofPlan> => {
  const roles = scriptIntegrityHashMismatchContractRoles(contracts);
  const evidence = await buildDirectSourceIndexEvidence(material);
  const plan = directPurposeFieldPlans(
    material,
    prover,
    ALL_PURPOSES_FIELDS,
    SCRIPT_INTEGRITY_HASH_MISMATCH_CATEGORY_LABEL,
  );
  const source = [
    ...(await directPurposeBindTransitions(material, prover)),
    ...(await directPurposeSourceTransitions({
      material,
      evidence,
      prover,
      plan,
      resolvedScriptHash: roles.sourceResolved.spendingScriptHash,
      witnessesScriptHash: roles.sourceWitnesses.spendingScriptHash,
    })),
  ];
  const walk = await allPurposesWalkTransitions({
    label: SCRIPT_INTEGRITY_HASH_MISMATCH_CATEGORY_LABEL,
    material,
    evidence,
    prover,
    plan,
    spendScriptHash: roles.allPurposesSpend.spendingScriptHash,
    probe: null,
    entryRedeemer: ({ indices, open }) =>
      Data.to(
        { Continue: [{ ...indices, opening: open(0) }] },
        SDK.ScriptIntegrityHashMismatchEntryRedeemer,
      ),
    exit: "terminal",
    ...(batch === undefined ? {} : { batch }),
  });
  return {
    evidence,
    plan,
    transitions: [...source, ...walk.transitions],
    final: walk.final,
    walk,
    ...scriptIntegrityHashMismatchVerdict(
      material,
      walk.final.facts.language_bitmap,
    ),
  };
};

/** The plan, refused before spending when the completed walk cannot
 * convict. */
export const requireConvictingScriptIntegrityHashMismatchProof = async (
  params: Parameters<typeof prepareScriptIntegrityHashMismatchProof>[0],
): Promise<ScriptIntegrityHashMismatchProofPlan> => {
  const prepared = await prepareScriptIntegrityHashMismatchProof(params);
  if (!prepared.convicts)
    throw new ScriptIntegrityHashMismatchHonestLeaf(
      prepared.mismatch
        ? "the leaf records an earlier reason for the mismatch; nothing to prove"
        : "the committed script integrity hash is the expected one; nothing to prove",
    );
  return prepared;
};

/** Whether the bound leaf convicts, without planning custody; `null` when it
 * does not, when a purpose's script or spent descriptor is absent and no
 * walk completes, or when a witness is not a versioned script or a spent
 * ledger value, mint item or output does not decode, which makes an earlier
 * phase the first fault. */
export const scriptIntegrityHashMismatchDetection = async (
  material: DirectScriptMaterial,
): Promise<{ readonly mismatch: boolean } | null> => {
  if (
    !directPurposeInputDescriptorsPresent(material) ||
    !witnessesDecode(material)
  )
    return null;
  const evidence = await buildDirectSourceIndexEvidence(material);
  const bitmap = walkedLanguageBitmap(material, evidence);
  if (bitmap === null) return null;
  const verdict = scriptIntegrityHashMismatchVerdict(material, bitmap);
  return verdict.convicts ? { mismatch: verdict.mismatch } : null;
};

/** The custody as the kit fits it. A paged walk role starts a page at every
 * transition and continues from the walk checkpoint its datum holds, at the
 * configured page size; every other role continues as planned after the
 * transition that wrote `datum` (`step01Datum` before the first). */
export const scriptIntegrityHashMismatchPaging = (
  proof: ScriptIntegrityHashMismatchProofPlan,
  step01Datum: string,
): DirectPurposePaging => {
  const transitionAt = (
    role: DirectPurposeRole,
    datum: string,
  ): DirectPurposeTransition => {
    if (isAllPurposesPagedRole(role) || role === "allPurposesSpendResolve")
      return proof.walk.transitionAt(role, datum);
    const matches = proof.transitions.filter(
      (transition, index) =>
        transition.role === role &&
        (index === 0
          ? step01Datum
          : proof.transitions[index - 1]!.datum
        ).toLowerCase() === datum.toLowerCase(),
    );
    if (matches.length !== 1)
      throw new Error(
        `scriptIntegrityHashMismatch ${role} thread datum matches ${matches.length.toString()} planned transitions`,
      );
    return matches[0]!;
  };
  return withDirectPurposeWalkPages({
    source: null,
    walk: {
      isPaged: isAllPurposesPagedRole,
      page: proof.walk.page,
    },
    transitionAt,
  });
};
