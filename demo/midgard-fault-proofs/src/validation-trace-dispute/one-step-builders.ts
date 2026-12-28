/** The hops of a thread of ours through the one-step resolution of a CEK core
 * step, past the game: from the boundary to the CEK resolver
 * (PrepareResolution), from it to the CEK core step binder (PrepareSelected),
 * and on through the step's arm chain and the settle to the award
 * (one-step-core-hops.ts). A CEK script selection goes from the CEK
 * resolver to the selection resolver (PrepareSelected), and from it to the
 * award with the selection's two yields (VerifyExecutionSelection). A CEK
 * context step goes from the CEK resolver to the context step resolver
 * (PrepareSelected), and on through the context's holders to the award
 * (one-step-context-hops.ts). A
 * canonical-decode step goes from the boundary to the canonical-decode
 * resolver and on to the award (one-step-canonical-decode.ts), and a step
 * of another phase from the boundary to the phase's resolver
 * (PrepareSelected) and from its semantic resolver to the award
 * (one-step-phase.ts), or, for a script-sources redeemer normalization
 * step, on through the redeemer item chain
 * (one-step-script-sources-redeemer.ts). Each hop
 * spends the thread, which pays
 * its fee up to the cap, or our wallet pays it all (move-fee.ts decides); its
 * successor keeps the thread's single token and carries the state the next
 * holder checks as an inline datum. */
import { plutusConstrFieldCbor } from "@al-ft/midgard-core/plutus-data-cbor";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import type { ValidationTraceSteps } from "@al-ft/midgard-validation/validation-machine";
import {
  Data,
  type LucidEvolution,
  type RedeemerContext,
  type Script,
  type TxBuilder,
  type UTxO,
  validatorToRewardAddress,
} from "@lucid-evolution/lucid";

import { outputWithDatumAndUnitPredicate } from "../tx-layout.js";
import { buildValidationCekExecutionSelectionAction } from "../validation-cek-selection.js";
import {
  canonicalDecodeHop,
  isValidationTraceCanonicalDecodeHolder,
} from "./one-step-canonical-decode.js";
import type { ValidationTraceFieldCarriage } from "./one-step-carriage.js";
import {
  isValidationTraceContextHolder,
  validationTraceContextHop,
} from "./one-step-context-hops.js";
import type { ValidationTraceContextItemReads } from "./one-step-context-item-hops.js";
import {
  cekCoreHop,
  isValidationTraceCoreHolder,
} from "./one-step-core-hops.js";
import {
  bytes,
  constr,
  continued,
  expiryHeaderOf,
  integer,
  stepDatum,
} from "./one-step-data.js";
import type { ValidationTraceFieldItemRouteReads } from "./one-step-field-item-route.js";
import { type ValidationTraceOneStepHolder } from "./one-step-holders.js";
import {
  isValidationTracePhaseHolder,
  phaseSemanticHop,
  type ValidationTracePhaseYieldListReads,
  type ValidationTracePhaseYieldReads,
} from "./one-step-phase.js";
import { type ValidationTraceOneStepPlan } from "./one-step-plan.js";
import {
  isScriptSourcesRedeemerChainHolder,
  isScriptSourcesRedeemerOwnHolder,
  scriptSourcesRedeemerHop,
  type ValidationTraceScriptSourcesRedeemerReads,
} from "./one-step-script-sources-redeemer.js";
import { withStagingReads } from "./one-step-staged.js";

/** The holders a hop spends, past the game. */
export type ValidationTraceHopHolder = Exclude<
  ValidationTraceOneStepHolder,
  "award"
>;

/** A hop: where its successor goes, what it carries and how it is redeemed. */
export type ValidationTraceHop = Readonly<{
  next: ValidationTraceOneStepHolder;
  /** The successor's inline datum. */
  datum: string;
  /** The redeemer, for the thread at `inputIndex` and its successor at
   * `outputIndex`, in the final transaction `context`. */
  redeemer: (
    inputIndex: bigint,
    outputIndex: bigint,
    context: RedeemerContext,
  ) => string;
  /** Whether the holder lets the prover alone move the thread. */
  proverOnly: boolean;
  /** What else the holder reads: further reference inputs, and the yields it
   * requires invoked by a zero withdrawal each, redeemed by `Void` but the
   * item yield `routedYield` names, which takes its route as its withdraw
   * redeemer in the final transaction. */
  reads?: Readonly<{
    references: readonly UTxO[];
    yields: readonly Script[];
    routedYield?: Readonly<{
      script: Script;
      redeemer: (context: RedeemerContext) => string;
    }>;
  }>;
}>;

/**
 * What a CEK script selection's hop reads: our trace, the selection's two
 * yields (authenticate, successor) with their authenticated references, and
 * the selected script's decode record under the script-decode policy, which
 * a selection that reads no program goes without.
 */
export type ValidationTraceSelectionReads = Readonly<{
  trace: ValidationTraceSteps;
  yields: Readonly<{
    references: readonly [UTxO, UTxO];
    scripts: readonly [Script, Script];
  }>;
  record: UTxO | undefined;
  scriptDecodePolicyId: string;
}>;

/** A phase resolver's hop (PrepareSelected): it commits the step's evidence
 * and hands the thread to the semantic resolver at `next`. */
const preparedHop = (
  plan: ValidationTraceOneStepPlan,
  datum: string,
  prover: string,
  next: ValidationTraceOneStepHolder,
): ValidationTraceHop => ({
  next,
  datum: stepDatum(
    prover,
    constr(0, [
      integer(1),
      plutusConstrFieldCbor(datum, [1, 0]),
      bytes(plan.evidenceHash),
    ]),
    expiryHeaderOf(datum),
  ),
  redeemer: (inputIndex, outputIndex) =>
    continued(
      constr(0, [
        integer(inputIndex),
        integer(outputIndex),
        integer(plan.semanticResolverIndex),
        plan.transitionCbor,
        plan.auxiliaryCbor,
      ]),
    ),
  proverOnly: true,
});

const datumOf = (utxo: UTxO): string => {
  if (typeof utxo.datum !== "string")
    throw new Error("validation-trace thread has no inline datum");
  return utxo.datum;
};

/**
 * The hop of the thread `utxo` of prover `prover`, held by `holder`, in the
 * one-step resolution `plan`; a selection's hop reads `selection`, a hop
 * through a context step's redeemer item step reads `item`, a phase
 * semantic resolver's hop reads `phaseYield`, the yield it invokes, and a
 * hop through a script-sources redeemer normalization step reads
 * `redeemerChain`, a canonical-decode item's observe hop of a field too
 * long to carry inline reads our publications of it, `carriage`, a holder
 * reading its field's item through a routed door takes `route`, and a staged
 * step's hops from the PrepareSelected move through its arm chain read its
 * `staging` outputs (one-step-staged.ts).
 */
export const validationTraceHop = ({
  plan,
  holder,
  utxo,
  prover,
  selection,
  item,
  phaseYield,
  phaseYieldList,
  redeemerChain,
  carriage,
  route,
  staging,
}: {
  readonly plan: ValidationTraceOneStepPlan;
  readonly holder: ValidationTraceHopHolder;
  readonly utxo: UTxO;
  readonly prover: string;
  readonly selection?: ValidationTraceSelectionReads;
  readonly item?: ValidationTraceContextItemReads;
  readonly phaseYield?: ValidationTracePhaseYieldReads | undefined;
  readonly phaseYieldList?: ValidationTracePhaseYieldListReads | undefined;
  readonly redeemerChain?: ValidationTraceScriptSourcesRedeemerReads;
  readonly carriage?: ValidationTraceFieldCarriage | undefined;
  /** The route of the item read the holder makes through a routed door. */
  readonly route?: ValidationTraceFieldItemRouteReads | undefined;
  readonly staging?: readonly UTxO[] | undefined;
}): ValidationTraceHop => {
  const datum = datumOf(utxo);
  if (plan.kind === "phase" && isScriptSourcesRedeemerChainHolder(holder))
    return scriptSourcesRedeemerHop({
      holder,
      datum,
      prover,
      transitionCbor: plan.transitionCbor,
      auxiliaryCbor: plan.auxiliaryCbor,
      reads: redeemerChain,
    });
  if (isValidationTraceContextHolder(holder))
    return validationTraceContextHop({
      plan,
      holder,
      datum,
      prover,
      ...(item === undefined ? {} : { item }),
    });
  if (isValidationTraceCanonicalDecodeHolder(holder)) {
    if (plan.kind !== "canonicalDecode")
      throw new Error(
        `validation-trace ${holder} holds a thread whose step is not a canonical-decode step`,
      );
    return canonicalDecodeHop({
      holder,
      datum,
      prover,
      semanticResolverIndex: plan.semanticResolverIndex,
      transitionCbor: plan.transitionCbor,
      step: plan.canonicalDecode,
      carriage,
      route,
    });
  }
  if (isValidationTracePhaseHolder(holder)) {
    if (plan.kind !== "phase")
      throw new Error(
        `validation-trace ${holder} holds a thread whose step is not a phase step`,
      );
    return holder === plan.phase.prepare
      ? preparedHop(plan, datum, prover, plan.phase.semantic)
      : phaseSemanticHop({
          datum,
          prover,
          ...(plan.phase.action === undefined
            ? {}
            : { action: plan.phase.action }),
          transitionCbor: plan.transitionCbor,
          evidenceCbors: plan.phase.evidenceCbors,
          ...(phaseYield === undefined ? {} : { itemYield: phaseYield }),
          ...(phaseYieldList === undefined
            ? {}
            : { yieldList: phaseYieldList }),
          route,
        });
  }
  if (isValidationTraceCoreHolder(holder))
    return withStagingReads(
      plan,
      holder,
      cekCoreHop({ plan, holder, datum, prover }),
      staging,
    );
  if (isScriptSourcesRedeemerOwnHolder(holder))
    throw new Error(
      `validation-trace ${holder} holds a thread whose step is not a script-sources redeemer normalization step`,
    );
  switch (holder) {
    case "boundary": {
      const threadDatum = Data.from(datum, SDKDa.CaseThreadDatum);
      const thread = threadDatum.data;
      if (thread === null)
        throw new Error("validation-trace boundary thread has no state");
      const preState = SDKDa.validationMachineStateDataFromCore(plan.preState);
      return {
        next:
          plan.kind === "canonicalDecode"
            ? "canonicalDecodePrepare"
            : plan.kind === "phase"
              ? plan.phase.prepare
              : "prepare",
        datum: Data.to(
          {
            fraud_prover: prover,
            data: {
              version: 1n,
              pre_state: preState,
              operator_successor_hash: thread.defender_high_hash,
              challenger_successor_hash: thread.challenger_high_hash,
            },
            expiry_header: threadDatum.expiry_header,
          },
          SDKDa.ValidationResolutionDatum,
        ),
        redeemer: (inputIndex, outputIndex) =>
          Data.to(
            {
              Continue: [
                {
                  PrepareResolution: {
                    input_index: inputIndex,
                    output_index: outputIndex,
                    evidence: { pre_state: preState },
                  },
                },
              ],
            },
            SDKDa.ValidationBoundarySpendRedeemer,
          ),
        proverOnly: true,
      };
    }
    case "prepare":
      return withStagingReads(
        plan,
        holder,
        preparedHop(
          plan,
          datum,
          prover,
          plan.kind === "selection"
            ? "selection"
            : plan.kind === "context"
              ? "context"
              : "core",
        ),
        staging,
      );
    case "selection": {
      if (plan.kind !== "selection" || selection === undefined)
        throw new Error(
          "validation-trace selection holds a thread whose step is not a CEK script selection",
        );
      const { trace, yields, record, scriptDecodePolicyId } = selection;
      return {
        next: "award",
        datum: stepDatum(
          prover,
          constr(0, [integer(1)]),
          expiryHeaderOf(datum),
        ),
        redeemer: (inputIndex, outputIndex, context) =>
          Data.to(
            {
              Continue: [
                buildValidationCekExecutionSelectionAction({
                  context,
                  trace,
                  stateIndex: plan.stateIndex,
                  inputIndex,
                  outputIndex,
                  yieldReferences: yields.references,
                  ...(record === undefined
                    ? {}
                    : { decodeRecordReference: record }),
                  scriptDecodePolicyId,
                }),
              ],
            },
            SDKDa.ValidationCekExecutionSelectionSpendRedeemer,
          ),
        proverOnly: false,
        reads: {
          references: [
            ...yields.references,
            ...(record === undefined ? [] : [record]),
          ],
          yields: yields.scripts,
        },
      };
    }
  }
};

export const validationTraceHopReferences = async (
  lucid: LucidEvolution,
  protocolParamsPolicyId: string,
  holder: ValidationTraceOneStepHolder,
  hop: ValidationTraceHop,
) =>
  holder === "contextTxInfo"
    ? [
        ...(hop.reads?.references ?? []),
        (await SDK.readProtocolSlotConfig(lucid, protocolParamsPolicyId)).utxo,
      ]
    : (hop.reads?.references ?? []);

/**
 * The hop `hop` of `thread`, carrying its token `unit` (reading the holder's
 * script from `reference`) to `address`, which keeps the thread's tokens and
 * its lovelace less `fee`, before completion; with the references the hop
 * reads and a zero withdrawal from each yield it invokes; signed by `prover`
 * when the holder needs it.
 */
export const buildValidationTraceHop = ({
  references,
  lucid,
  thread,
  unit,
  reference,
  hop,
  address,
  prover,
  fee,
  validFrom,
  validTo,
}: {
  readonly references?: readonly UTxO[];
  readonly lucid: LucidEvolution;
  readonly thread: UTxO;
  readonly unit: string;
  readonly reference: UTxO;
  readonly hop: ValidationTraceHop;
  readonly address: string;
  readonly prover: string;
  readonly fee: bigint;
  readonly validFrom: number;
  readonly validTo: number;
}): TxBuilder => {
  let tx = lucid
    .newTx()
    .collectFrom([thread], (ctx: RedeemerContext) =>
      hop.redeemer(
        SDK.requireInputIndex(ctx, thread, "thread"),
        SDK.requireUniqueOutputIndex(
          ctx.outputs,
          outputWithDatumAndUnitPredicate({ address, datum: hop.datum, unit }),
          "thread successor",
        ),
        ctx,
      ),
    )
    .readFrom([reference, ...(references ?? hop.reads?.references ?? [])]);
  const network = lucid.config().network;
  if (network === undefined)
    throw new Error("validation-trace hop has no network");
  const routed = hop.reads?.routedYield;
  for (const script of hop.reads?.yields ?? [])
    tx = tx.withdraw(
      validatorToRewardAddress(network, script),
      0n,
      routed !== undefined && routed.script.script === script.script
        ? (ctx: RedeemerContext) => routed.redeemer(ctx)
        : Data.void(),
    );
  tx = tx.pay
    .ToContract(
      address,
      { kind: "inline", value: hop.datum },
      { ...thread.assets, lovelace: (thread.assets.lovelace ?? 0n) - fee },
    )
    .validFrom(validFrom)
    .validTo(validTo);
  return hop.proverOnly ? tx.addSignerKey(prover) : tx;
};
