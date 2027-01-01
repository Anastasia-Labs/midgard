/** One custody transition of a direct purpose thread: the role it spends,
 * the role it pays, the exact next datum, the fields it opens and the
 * redeemer built against Lucid's completed layout. */
import type * as SDK from "@al-ft/midgard-sdk/fraud-proof";
import { Data, type RedeemerContext, type UTxO } from "@lucid-evolution/lucid";

import { createDirectFieldPlan } from "../direct-script-derivation/field-plan.js";
import type { DirectScriptMaterial } from "../direct-script-derivation/material.js";
import type { DirectPurposeRole } from "./family.js";

export type DirectPurposeIndices = {
  readonly input_index: bigint;
  readonly output_index: bigint;
};

export type DirectPurposeRedeemerArgs = {
  readonly indices: DirectPurposeIndices;
  readonly open: (field: number) => SDK.FieldOpening;
  readonly ctx: RedeemerContext;
  readonly thread: UTxO;
  readonly unit: string;
  readonly nextAddress: string;
};

export type DirectPurposeTransition = {
  readonly label: string;
  readonly role: DirectPurposeRole;
  readonly next: DirectPurposeRole;
  readonly datum: string;
  readonly fields: readonly number[];
  /** A PHAS membership withdrawal rides the transaction. */
  readonly membership?: { readonly redeemer: string };
  readonly redeemer: (args: DirectPurposeRedeemerArgs) => string;
  /** Set on the first transition of each page of a proof-opening run. */
  readonly paged?: {
    readonly run: DirectPurposePagedRun;
    readonly start: number;
  };
};

/** Pages over `count` items whose transactions open MPF proofs per item: the
 * page from `start` of `size` items continues a thread holding
 * `datumAt(start)` at `role`. Datums inside a page depend on its size; the
 * datum at a page boundary depends only on the position. */
export type DirectPurposePagedRun = {
  readonly role: DirectPurposeRole;
  readonly count: number;
  /** The configured maximum page size. */
  readonly batch: number;
  readonly datumAt: (start: number) => string;
  readonly page: (
    start: number,
    size: number,
  ) => readonly DirectPurposeTransition[];
};

/** Every page of `run` at its configured size, each first transition marked
 * with its run and start. */
export const pagedRunTransitions = (
  run: DirectPurposePagedRun,
): readonly DirectPurposeTransition[] =>
  pages(run.count, run.batch).flatMap(([start, size]) =>
    run
      .page(start, size)
      .map((transition, index) =>
        index === 0 ? { ...transition, paged: { run, start } } : transition,
      ),
  );

export type DirectPurposeFieldPlan = ReturnType<typeof createDirectFieldPlan>;

/** Every field a thread transition can open: the input, output, observer,
 * mint, witness and redeemer fields. */
export const DIRECT_PURPOSE_FIELDS: readonly number[] = [0, 1, 2, 3, 5, 6, 8];

/** Every field the thread opens, planned once from the bound source. */
export const directPurposeFieldPlans = (
  material: DirectScriptMaterial,
  prover: string,
  fields: readonly number[] = DIRECT_PURPOSE_FIELDS,
  label = "direct purpose",
): ((field: number) => DirectPurposeFieldPlan) => {
  const plans = new Map(
    fields.map((field) => [
      field,
      createDirectFieldPlan(material, field, prover),
    ]),
  );
  return (field) => {
    const plan = plans.get(field);
    if (plan === undefined)
      throw new Error(`${label}: field ${field.toString()} unplanned`);
    return plan;
  };
};

export const stepDatum = <T>(
  prover: string,
  data: T,
  schema: { fraud_prover: string; data: T | null },
): string => Data.to({ fraud_prover: prover, data } as never, schema as never);

/** Bounded page boundaries over `count` items: [start, budget] pairs. */
export const pages = (
  count: number,
  size: number,
): readonly (readonly [number, number])[] => {
  if (!Number.isSafeInteger(size) || size <= 0)
    throw new Error("direct purpose: page size must be positive");
  const result: (readonly [number, number])[] = [];
  for (let start = 0; start < count; start += size)
    result.push([start, Math.min(size, count - start)]);
  return result;
};

/** One bounded page's progress arguments at `start` of `phase`. */
export const progressArgs =
  (
    plan: DirectPurposeFieldPlan,
    phase: "Certifying" | "Walking",
    start: number,
    budget: number,
  ) =>
  ({ indices, open }: Pick<DirectPurposeRedeemerArgs, "indices" | "open">) => ({
    ...indices,
    opening: open(plan.fieldIndex),
    checkpoint_bytes: plan.position(phase, start).checkpointBytes,
    budget: BigInt(budget),
  });

/** Grammar certification always takes at least one bounded step, even over
 * an empty field, because the certify worker requires a positive budget. */
export const grammarPages = (
  count: number,
  size: number,
): readonly (readonly [number, number])[] =>
  count === 0 ? [[0, 1]] : pages(count, size);
