/**
 * `StructuredDataCarriage` tree planning and local/on-chain datum resolution
 * for `transition_trace` proofs (including arbitrarily deep multi-MPF proofs).
 */

import { aikenSerialisedPlutusDataCborPreservingMapOrder } from "@al-ft/midgard-core/plutus-data-cbor";
import { requireReferenceInputIndex } from "@al-ft/midgard-sdk/core";
import type { TransitionTraceStructuredEvidence } from "@al-ft/midgard-sdk/fraud-proof";
import {
  Constr,
  Data,
  type LucidEvolution,
  type RedeemerContext,
  type UTxO,
} from "@lucid-evolution/lucid";

import {
  isPrerequisiteTurn,
  type PrerequisiteTurn,
} from "../fault-proof-turn.js";
import type { ProofMaterialsAccess } from "../workflow/proof-materials-view.js";
import {
  structuredDataPublicationPlan,
  type StructuredDataTree,
  structuredDataTreeData,
} from "../workflow/structured-data-preimage.js";
import {
  resolveTransitionTraceDataCarriage,
  resolveTransitionTraceProofCarriage,
  transitionTraceRouteProofNeedsCarriage,
} from "./proof-carriage.js";
import {
  transitionProofCbor,
  type TransitionProofInput,
} from "./proof-material.js";

export type TransitionTraceStructuredCarriagePlan = {
  readonly proofCbor: string;
  readonly tree: StructuredDataTree;
  readonly publicationDatums: readonly string[];
  readonly evidenceData: (
    ctx: RedeemerContext,
    referenceUtxos: readonly UTxO[],
  ) => TransitionTraceStructuredEvidence;
};

/** Evaluates a `StructuredDataTree` locally against its publication datums (twin of `StructuredDataCarriage.presolve`). */
export const resolveStructuredDataTreeLocally = (
  tree: StructuredDataTree,
  publicationDatums: readonly string[],
): Data => {
  const evalNode = (node: StructuredDataTree): Data => {
    switch (node.kind) {
      case "reference":
        return Data.from(publicationDatums[node.index]!);
      case "constructor":
        return new Constr(node.tag, evalNode(node.fields) as Data[]);
      case "list":
        return node.items.map(evalNode);
      case "map":
        return new Map(node.items.map(([k, v]) => [evalNode(k), evalNode(v)]));
      case "bytes_parts":
        return node.items.map((item) => evalNode(item) as string).join("");
      case "list_parts":
        return node.items.flatMap((item) => evalNode(item) as Data[]);
      case "map_parts": {
        const out = new Map<Data, Data>();
        for (const item of node.items) {
          for (const [k, v] of evalNode(item) as Map<Data, Data>) {
            out.set(k, v);
          }
        }
        return out;
      }
    }
  };
  return evalNode(tree);
};

/** Plans `StructuredDataCarriage` publication datums & evidence tree for a `TransitionFaultProof`. */
export const planTransitionTraceStructuredCarriage = (
  proofInput: TransitionProofInput,
): TransitionTraceStructuredCarriagePlan => {
  const proofCbor = aikenSerialisedPlutusDataCborPreservingMapOrder(
    transitionProofCbor(proofInput),
  );
  const planned = structuredDataPublicationPlan(proofCbor);
  return {
    proofCbor,
    tree: planned.tree,
    publicationDatums: planned.publicationDatums,
    evidenceData: (ctx, referenceUtxos) => ({
      StructuredEvidence: {
        tree: structuredDataTreeData(planned.tree, (index) =>
          requireReferenceInputIndex(
            ctx,
            referenceUtxos[index]!,
            "transition-trace structured evidence datum",
          ),
        ),
      },
    }),
  };
};

export const resolveTransitionTraceStructuredCarriage = async ({
  lucid,
  address,
  proof,
  materials,
  publish = false,
}: {
  readonly lucid: LucidEvolution;
  readonly address: string;
  readonly proof: TransitionProofInput;
  readonly materials?: ProofMaterialsAccess;
  readonly publish?: boolean;
}): Promise<
  | {
      readonly plan: TransitionTraceStructuredCarriagePlan;
      readonly utxos: readonly UTxO[];
    }
  | PrerequisiteTurn
> => {
  const plan = planTransitionTraceStructuredCarriage(proof);
  const utxos = await resolveTransitionTraceDataCarriage({
    lucid,
    address,
    datums: plan.publicationDatums,
    materials,
    publish,
  });
  if (isPrerequisiteTurn(utxos)) return utxos;
  return { plan, utxos };
};

/** Resolves route or final proof references for either legacy Arm 0 or Wave-1 Arm 1 (`StructuredCarriage`). */
export const resolveTransitionProofStepCarriage = async ({
  lucid,
  address,
  proof,
  finalIndex,
  structured,
  isRoute,
  materials,
  publish = false,
}: {
  readonly lucid: LucidEvolution;
  readonly address: string;
  readonly proof: TransitionProofInput;
  readonly finalIndex: number;
  readonly structured: boolean;
  readonly isRoute: boolean;
  readonly materials?: ProofMaterialsAccess;
  readonly publish?: boolean;
}): Promise<
  | {
      readonly proofReferences: readonly UTxO[];
      readonly structuredCarriage?: {
        readonly plan: TransitionTraceStructuredCarriagePlan;
        readonly utxos: readonly UTxO[];
      };
      readonly structuredEvidence?: (
        ctx: RedeemerContext,
      ) => TransitionTraceStructuredEvidence;
    }
  | PrerequisiteTurn
> => {
  if (structured) {
    const resolved = await resolveTransitionTraceStructuredCarriage({
      lucid,
      address,
      proof,
      materials,
      publish,
    });
    if (isPrerequisiteTurn(resolved)) return resolved;
    return {
      proofReferences: resolved.utxos,
      structuredCarriage: resolved,
      structuredEvidence: (ctx) =>
        resolved.plan.evidenceData(ctx, resolved.utxos),
    };
  }
  const needsLegacyCarriage =
    finalIndex === 4 ||
    finalIndex === 5 ||
    (isRoute && transitionTraceRouteProofNeedsCarriage(proof));
  if (!needsLegacyCarriage) {
    return { proofReferences: [] };
  }
  const refs = await resolveTransitionTraceProofCarriage({
    lucid,
    address,
    proof,
    materials,
    publish,
  });
  if (isPrerequisiteTurn(refs)) return refs;
  return { proofReferences: refs };
};
