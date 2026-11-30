import { type MidgardValidationPhaseName } from "@al-ft/midgard-core";
import {
  type DecodedMidgardAddress,
  type MidgardTxOutput,
  type ScriptLanguageName,
} from "@al-ft/midgard-core/codec";

import { type MidgardLedgerTx } from "../ledger-tx/types.js";
import {
  MidgardRedeemerPointer,
  MidgardScriptPurpose,
} from "../midgard-redeemers.js";
import { type RejectSubject } from "../reject-subject.js";
import {
  ResolvedScriptSource,
  ScriptSource,
  scriptSourceFromVersionedScript,
} from "../script-source.js";
import { RejectedTx } from "../types.js";
import { CandidateNode } from "./candidate-graph.js";

export type ResolvedReferenceInput = {
  readonly outRefHex: string;
  readonly output: MidgardTxOutput;
  readonly decodedAddress?: DecodedMidgardAddress;
};

export type ResolvedReferenceInputs = {
  /** The spent outputs, in canonical out-ref order. */
  readonly spent: readonly ResolvedReferenceInput[];
  readonly inputs: readonly ResolvedReferenceInput[];
  readonly scriptSources: readonly ScriptSource[];
};

export type RequiredScriptExecution = {
  readonly purpose: MidgardScriptPurpose;
  readonly pointer: MidgardRedeemerPointer;
  readonly resolved: ResolvedScriptSource;
};

export type LocalScriptValidationResult =
  | { readonly kind: "accepted" }
  | {
      readonly kind: "rejected";
      readonly code: RejectedTx["code"];
      readonly detail: string;
      readonly consensusPhase: MidgardValidationPhaseName;
      readonly subject?: RejectSubject;
    };

const collectInlineScriptSources = (
  ledgerTx: MidgardLedgerTx,
): readonly ScriptSource[] =>
  ledgerTx.scriptWitnesses.map((witness) =>
    scriptSourceFromVersionedScript(
      witness.script,
      "inline",
      `script_wit:${witness.index}`,
      witness.hash.toString("hex"),
    ),
  );

/**
 * The transaction's script-source universe in lookup order: the reference
 * scripts of every resolved output (spent and reference inputs, already
 * collected in canonical out-ref order during input resolution) before the
 * inline script witnesses. A purpose resolves to the first source with its
 * hash, so an inline witness whose script a resolved output already carries is
 * never used.
 */
export const collectScriptSources = (
  node: CandidateNode,
  resolved: ResolvedReferenceInputs,
): readonly ScriptSource[] => [
  ...resolved.scriptSources,
  ...collectInlineScriptSources(node.candidate.ledgerTx),
];

const scriptLanguageForExecution = (
  execution: RequiredScriptExecution,
): ScriptLanguageName | undefined => {
  switch (execution.resolved.version) {
    case "PlutusV3":
      return "PlutusV3";
    case "MidgardV1":
      return "MidgardV1";
    case "NativeCardano":
      return undefined;
  }
};

export const requiredScriptLanguages = (
  executions: readonly RequiredScriptExecution[],
): readonly ScriptLanguageName[] =>
  Array.from(
    new Set(
      executions.flatMap((execution) => {
        const language = scriptLanguageForExecution(execution);
        return language === undefined ? [] : [language];
      }),
    ),
  ).sort();
