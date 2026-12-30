import { asDataType } from "@al-ft/midgard-core/lucid-data";
import { type OutRefLike } from "@al-ft/midgard-core/out-ref";
import { Data, Network } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { MintingValidator, SpendingValidator } from "../../../common.js";
import { buildFieldGrammarCertificateValidator } from "../../field-grammar-certificate.build-field-grammar-certificate-validator.js";
import {
  applyBlueprintParams,
  declaredParameters,
  deriveValidationTraceDeploymentId,
  type FaultProofBlueprint,
  getBlueprintValidator,
  getUnappliedScript,
  makeSpendingValidator,
  tryBuild,
} from "../blueprint.js";
import {
  buildCekContextTail,
  completeCekContextStages,
} from "../cek-context.js";
import { buildCekCoreStages, cekCoreEntryHashes } from "../cek-core.js";
import {
  VALIDATION_TRACE_DISPUTE_STEP_COUNT,
  VALIDATION_TRACE_RESOLVER_COUNT,
} from "../titles.js";
import {
  buildCekRedeemerItemStages,
  buildScriptSourcesRedeemerItemStages,
} from "./shared-redeemer-item.js";
import { buildValidationTraceYields } from "./validation-trace-dispute.build-validation-trace-yields.js";
import { buildValidationCaseContracts } from "./validation-trace-dispute.case-contracts.js";
import { type ValidationTraceDisputeFaultProofContracts } from "./validation-trace-dispute.types.js";
import { VALIDATION_TRACE_DISPUTE_FAULT_PROOF_TITLES as validationTraceTitles } from "./validation-trace-dispute.validation-trace-dispute-fault-proof-titles.js";
import {
  VALIDATION_TRACE_SEMANTIC_RESOLVER_GROUP_SIZES,
  VALIDATION_TRACE_SEMANTIC_RESOLVER_GROUPS,
} from "./validation-trace-dispute.validation-trace-semantic-resolver-group-sizes.js";

export const buildValidationTraceDisputeChain = ({
  blueprint,
  network,
  hubOraclePolicyId,
  fraudProofCataloguePolicyId,
  computationThread,
  fieldPreimageCertificatePolicyId,
  scriptDecodePolicyId,
  referenceScriptAuthPolicyId,
  disputeBondLovelace,
  caseConfigInitializationNonce,
  protocolParamsPolicyId,
}: {
  readonly blueprint: FaultProofBlueprint;
  readonly network: Network;
  readonly hubOraclePolicyId: string;
  readonly fraudProofCataloguePolicyId: string;
  readonly computationThread: MintingValidator;
  readonly fieldPreimageCertificatePolicyId: string;
  readonly scriptDecodePolicyId: string;
  readonly referenceScriptAuthPolicyId: string;
  readonly disputeBondLovelace: bigint;
  readonly caseConfigInitializationNonce: OutRefLike;
  readonly protocolParamsPolicyId: string;
}): Effect.Effect<
  ValidationTraceDisputeFaultProofContracts["validationTraceDispute"],
  Error
> =>
  Effect.gen(function* () {
    // The field grammar certificate policy the stages that read a
    // variable-width field's item take: a pure function of the blueprint and
    // the field-preimage certificate policy, as the protocol's own
    // certificate validator is.
    const fieldGrammarCertificatePolicyId = yield* tryBuild(
      "Failed to build field grammar certificate policy",
      () =>
        buildFieldGrammarCertificateValidator({
          blueprint,
          network,
          fieldPreimageCertificatePolicyId,
        }).policyId,
    );
    // The case and its hand-off scripts. From Defend on, a thread carries a
    // token of the case policy, so every validator a thread passes through
    // takes the case policy as its thread policy. Only the opener and the
    // source still hold computation-thread tokens.
    const caseContracts = yield* tryBuild(
      "Failed to build validation-case contracts",
      () =>
        buildValidationCaseContracts({
          blueprint,
          network,
          hubOraclePolicyId,
          computationThreadPolicyId: computationThread.policyId,
          disputeBondLovelace,
          protocolParamsPolicyId,
          caseConfigInitializationNonce,
        }),
    );
    const { caseConfig, threadExpiry, award } = caseContracts;
    const caseValidator = caseContracts.case;
    const threadPolicyId = caseValidator.policyId;
    // Resolution/staging/context/CEK holders read `thread_expiry_v1` from the
    // 3-field StepDatum's `ThreadExpiryHeaderV1` rather than taking it as a
    // script parameter.
    const applyHolder = (title: string, params: readonly Data[]): string =>
      applyBlueprintParams(blueprint, title, params);

    const disputeBond = yield* tryBuild(
      "Failed to build validation-dispute bond validator",
      () =>
        makeSpendingValidator(
          network,
          applyBlueprintParams(blueprint, validationTraceTitles.disputeBond, [
            threadPolicyId,
          ]),
        ),
    );

    const cekCoreStages = yield* tryBuild(
      "Failed to build bounded CEK core stages",
      () =>
        buildCekCoreStages(
          blueprint,
          network,
          award.spendingScriptHash,
          threadPolicyId,
        ),
    );
    const deploymentId = deriveValidationTraceDeploymentId(
      fraudProofCataloguePolicyId,
    );
    const cekContextTail = yield* tryBuild(
      "Failed to build CEK context return stages",
      () =>
        buildCekContextTail(
          blueprint,
          network,
          award.spendingScriptHash,
          threadPolicyId,
          fieldPreimageCertificatePolicyId,
          protocolParamsPolicyId,
        ),
    );
    const cekContextItemStages = yield* tryBuild(
      "Failed to build shared CEK item stages",
      () =>
        buildCekRedeemerItemStages({
          blueprint,
          network,
          computationThreadPolicyId: threadPolicyId,
          deploymentId,
          returnScriptHash: cekContextTail.itemReturn.spendingScriptHash,
        }),
    );
    const cekContextStages = yield* tryBuild(
      "Failed to complete CEK context stages",
      () =>
        completeCekContextStages(
          blueprint,
          network,
          cekContextTail,
          cekContextItemStages.entry.spendingScriptHash,
          threadPolicyId,
        ),
    );
    const sharedItem = yield* tryBuild(
      "Failed to build shared ScriptSources redeemer item chain",
      () =>
        buildScriptSourcesRedeemerItemStages({
          blueprint,
          network,
          computationThreadPolicyId: threadPolicyId,
          deploymentId,
          awardScriptHash: award.spendingScriptHash,
        }),
    );
    const scriptSourcesStageOneRedeemerStages = {
      envelope: sharedItem.entry,
      traversalNormalizer: sharedItem.traversalNormalizer,
      outerNormalizer: sharedItem.outerNormalizer,
      sourceAuthenticator: sharedItem.sourceAuthenticator,
      executors: sharedItem.executors,
      foldMapExecutor: sharedItem.executors[0]!,
      finalizeFrameExecutor: sharedItem.executors[1]!,
      settlement: sharedItem.settlement,
    } as const;

    const semanticTitles = Object.values(validationTraceTitles.semantics);
    const proofItem = yield* tryBuild(
      "Failed to build validation-trace proof-item validator",
      () =>
        makeSpendingValidator(
          network,
          getUnappliedScript(blueprint, validationTraceTitles.proofItem),
        ),
    );
    const canonicalDecodeItemSettlement = yield* tryBuild(
      "Failed to build validation-trace canonical item settlement",
      () =>
        makeSpendingValidator(
          network,
          applyHolder(
            validationTraceTitles.canonicalDecodeItemStages.settlement,
            [award.spendingScriptHash, threadPolicyId],
          ),
        ),
    );
    const canonicalDecodeItemProof = yield* tryBuild(
      "Failed to build validation-trace canonical item proof verifier",
      () =>
        makeSpendingValidator(
          network,
          applyHolder(validationTraceTitles.canonicalDecodeItemStages.proof, [
            canonicalDecodeItemSettlement.spendingScriptHash,
            threadPolicyId,
          ]),
        ),
    );
    const canonicalDecodeItemObserve = yield* tryBuild(
      "Failed to build validation-trace canonical item observer",
      () =>
        makeSpendingValidator(
          network,
          applyHolder(validationTraceTitles.canonicalDecodeItemStages.observe, [
            canonicalDecodeItemProof.spendingScriptHash,
            threadPolicyId,
            proofItem.spendingScriptHash,
            fieldPreimageCertificatePolicyId,
            fieldGrammarCertificatePolicyId,
          ]),
        ),
    );
    const canonicalDecodeItemSource = yield* tryBuild(
      "Failed to build validation-trace canonical item source binder",
      () =>
        makeSpendingValidator(
          network,
          applyHolder(validationTraceTitles.canonicalDecodeItemStages.source, [
            canonicalDecodeItemObserve.spendingScriptHash,
            threadPolicyId,
          ]),
        ),
    );
    const canonicalDecodeItemStages = {
      source: canonicalDecodeItemSource,
      observe: canonicalDecodeItemObserve,
      proof: canonicalDecodeItemProof,
      settlement: canonicalDecodeItemSettlement,
    } as const;
    /**
     * Every parameter any semantic resolver declares, keyed by the name the
     * compiler recorded for it.
     *
     * The semantic family is deployed by iterating a title list, so the loop
     * cannot carry a hand-written argument list per title without drifting from
     * what the validators declare — which is precisely how the ten resolvers
     * that gained `field_preimage_certificate_policy_id` kept being
     * deployed with two arguments and became always-succeeds scripts.
     * Resolving each declared parameter BY NAME makes the blueprint the only
     * authority on both the count and the order: a resolver that grows a
     * parameter is served automatically if the name is known, and refused
     * loudly if it is not. A count-only rule could not work here anyway — the
     * canonical-decode item resolver declares a parameter set that is
     * different entirely, not `award_script_hash` plus one.
     */
    const semanticResolverParameterValues = new Map<string, Data>([
      ["award_script_hash", award.spendingScriptHash],
      ["arm_script_hashes", cekCoreEntryHashes(cekCoreStages)],
      [
        "cek_context_control_script_hash",
        cekContextStages.control.spendingScriptHash,
      ],
      ["reference_script_auth_policy_id", referenceScriptAuthPolicyId],
      ["computation_thread_policy_id", threadPolicyId],
      [
        "field_preimage_certificate_policy_id",
        fieldPreimageCertificatePolicyId,
      ],
      ["field_grammar_certificate_policy_id", fieldGrammarCertificatePolicyId],
      [
        "source_binder_script_hash",
        canonicalDecodeItemSource.spendingScriptHash,
      ],
      ["proof_item_script_hash", proofItem.spendingScriptHash],
    ]);
    const semanticResolverParams = (title: string): readonly Data[] =>
      declaredParameters(getBlueprintValidator(blueprint, title)).map(
        (parameter) => {
          const value = semanticResolverParameterValues.get(parameter.title);
          if (value === undefined) {
            throw new Error(
              `Semantic resolver "${title}" declares parameter ` +
                `"${parameter.title}", which this deployment builder has no value ` +
                "for. Add it to the semantic-resolver parameter set rather than " +
                "deploying the resolver under-applied.",
            );
          }
          return value;
        },
      );
    const builtSemanticResolvers: SpendingValidator[] = [];
    for (const [index, title] of semanticTitles.entries()) {
      builtSemanticResolvers.push(
        yield* tryBuild(
          `Failed to build validation-trace semantic resolver ${index.toString()}`,
          () =>
            makeSpendingValidator(
              network,
              applyBlueprintParams(
                blueprint,
                title,
                semanticResolverParams(title),
              ),
            ),
        ),
      );
    }
    if (builtSemanticResolvers.length !== 82) {
      return yield* Effect.fail(
        new Error("Validation-trace semantic resolver set is incomplete"),
      );
    }
    const baseSemanticResolvers = [
      builtSemanticResolvers[0]!,
      builtSemanticResolvers[1]!,
      builtSemanticResolvers[2]!,
      builtSemanticResolvers[3]!,
      builtSemanticResolvers[4]!,
      builtSemanticResolvers[5]!,
      builtSemanticResolvers[6]!,
      builtSemanticResolvers[7]!,
      builtSemanticResolvers[8]!,
      builtSemanticResolvers[9]!,
      builtSemanticResolvers[10]!,
      builtSemanticResolvers[11]!,
      builtSemanticResolvers[12]!,
      builtSemanticResolvers[13]!,
      builtSemanticResolvers[14]!,
      builtSemanticResolvers[15]!,
      builtSemanticResolvers[16]!,
      builtSemanticResolvers[17]!,
      builtSemanticResolvers[18]!,
      builtSemanticResolvers[19]!,
      builtSemanticResolvers[20]!,
      builtSemanticResolvers[21]!,
      builtSemanticResolvers[22]!,
      builtSemanticResolvers[23]!,
      builtSemanticResolvers[24]!,
      builtSemanticResolvers[25]!,
      builtSemanticResolvers[26]!,
      builtSemanticResolvers[27]!,
      builtSemanticResolvers[28]!,
      builtSemanticResolvers[29]!,
      builtSemanticResolvers[30]!,
      builtSemanticResolvers[31]!,
      builtSemanticResolvers[32]!,
      builtSemanticResolvers[33]!,
      builtSemanticResolvers[34]!,
      builtSemanticResolvers[35]!,
      builtSemanticResolvers[36]!,
      builtSemanticResolvers[37]!,
      builtSemanticResolvers[38]!,
      builtSemanticResolvers[39]!,
      builtSemanticResolvers[40]!,
      builtSemanticResolvers[41]!,
      builtSemanticResolvers[42]!,
      builtSemanticResolvers[43]!,
      builtSemanticResolvers[44]!,
      builtSemanticResolvers[45]!,
      builtSemanticResolvers[46]!,
      builtSemanticResolvers[47]!,
      builtSemanticResolvers[48]!,
      builtSemanticResolvers[49]!,
      builtSemanticResolvers[50]!,
      builtSemanticResolvers[51]!,
      builtSemanticResolvers[52]!,
      builtSemanticResolvers[53]!,
      builtSemanticResolvers[54]!,
      builtSemanticResolvers[55]!,
      builtSemanticResolvers[56]!,
      builtSemanticResolvers[57]!,
      builtSemanticResolvers[58]!,
      builtSemanticResolvers[59]!,
      builtSemanticResolvers[60]!,
      builtSemanticResolvers[61]!,
      builtSemanticResolvers[62]!,
      builtSemanticResolvers[63]!,
      builtSemanticResolvers[64]!,
      builtSemanticResolvers[65]!,
      builtSemanticResolvers[66]!,
      builtSemanticResolvers[67]!,
      builtSemanticResolvers[68]!,
      builtSemanticResolvers[69]!,
      builtSemanticResolvers[70]!,
      builtSemanticResolvers[71]!,
      builtSemanticResolvers[72]!,
      builtSemanticResolvers[73]!,
      builtSemanticResolvers[74]!,
      builtSemanticResolvers[75]!,
      builtSemanticResolvers[76]!,
      builtSemanticResolvers[77]!,
      builtSemanticResolvers[78]!,
      builtSemanticResolvers[79]!,
      builtSemanticResolvers[80]!,
      builtSemanticResolvers[81]!,
    ] as const;
    const semanticResolvers = [
      ...baseSemanticResolvers,
      sharedItem.entry,
    ] as const;
    const yields = yield* buildValidationTraceYields({
      applyHolder,
      semanticTitles,
      builtSemanticResolvers,
      award,
      fieldPreimageCertificatePolicyId,
      fieldGrammarCertificatePolicyId,
      scriptDecodePolicyId,
    });
    const semanticResolverGroups = Object.values(
      VALIDATION_TRACE_SEMANTIC_RESOLVER_GROUPS,
    ).map((group) => group.map((index) => semanticResolvers[index]!));
    const semanticResolverHashesSchema = Data.Array(Data.Bytes());
    type SemanticResolverHashes = Data.Static<
      typeof semanticResolverHashesSchema
    >;
    const SemanticResolverHashes = asDataType<SemanticResolverHashes>(
      semanticResolverHashesSchema,
    );

    const prepareTitles = Object.entries(
      validationTraceTitles.prepares,
    ) as readonly (readonly [
      keyof typeof VALIDATION_TRACE_SEMANTIC_RESOLVER_GROUP_SIZES,
      string,
    ])[];
    const builtPrepareResolvers: SpendingValidator[] = [];
    for (const [index, [phase, title]] of prepareTitles.entries()) {
      const expectedGroupSize =
        VALIDATION_TRACE_SEMANTIC_RESOLVER_GROUP_SIZES[phase];
      const groupSize = semanticResolverGroups[index]!.length;
      if (groupSize !== expectedGroupSize) {
        return yield* Effect.fail(
          new Error(
            `Validation-trace prepare resolver "${title}" routes into ` +
              `${expectedGroupSize.toString()} semantic resolver(s) on chain ` +
              `but ${groupSize.toString()} were deployed for it`,
          ),
        );
      }
      const semanticResolverHashesData = Data.from(
        Data.to(
          semanticResolverGroups[index]!.map(
            ({ spendingScriptHash }) => spendingScriptHash,
          ),
          SemanticResolverHashes,
        ),
      ) as Data;
      builtPrepareResolvers.push(
        yield* tryBuild(
          `Failed to build validation-trace prepare resolver ${index.toString()}`,
          () =>
            makeSpendingValidator(
              network,
              applyHolder(title, [semanticResolverHashesData, threadPolicyId]),
            ),
        ),
      );
    }
    if (builtPrepareResolvers.length !== VALIDATION_TRACE_RESOLVER_COUNT) {
      return yield* Effect.fail(
        new Error("Validation-trace prepare resolver set is incomplete"),
      );
    }
    const prepareResolvers = [
      builtPrepareResolvers[0]!,
      builtPrepareResolvers[1]!,
      builtPrepareResolvers[2]!,
      builtPrepareResolvers[3]!,
      builtPrepareResolvers[4]!,
      builtPrepareResolvers[5]!,
      builtPrepareResolvers[6]!,
      builtPrepareResolvers[7]!,
      builtPrepareResolvers[8]!,
      builtPrepareResolvers[9]!,
      builtPrepareResolvers[10]!,
      builtPrepareResolvers[11]!,
      builtPrepareResolvers[12]!,
    ] as const;

    const resolvers = [
      prepareResolvers[0],
      prepareResolvers[1],
      prepareResolvers[2],
      prepareResolvers[3],
      prepareResolvers[4],
      prepareResolvers[5],
      prepareResolvers[6],
      prepareResolvers[7],
      prepareResolvers[8],
      prepareResolvers[9],
      prepareResolvers[10],
      prepareResolvers[11],
      prepareResolvers[12],
    ] as const;
    if (
      new Set(resolvers.map(({ spendingScriptHash }) => spendingScriptHash))
        .size !== VALIDATION_TRACE_RESOLVER_COUNT
    ) {
      return yield* Effect.fail(
        new Error("Validation-trace resolver hashes must be distinct"),
      );
    }
    // `boundary_v1` dispatches on a one-step resolver index over this list and
    // does not re-check its length against `resolver_count`: the deployed list
    // is trusted on chain, so the cardinality is pinned here.
    const resolverCount: number = resolvers.length;
    if (resolverCount !== VALIDATION_TRACE_RESOLVER_COUNT) {
      return yield* Effect.fail(
        new Error(
          `Validation-trace boundary routes over ${VALIDATION_TRACE_RESOLVER_COUNT.toString()} ` +
            `one-step resolvers but ${resolverCount.toString()} were deployed`,
        ),
      );
    }
    const resolverHashesSchema = Data.Array(Data.Bytes());
    type ResolverHashes = Data.Static<typeof resolverHashesSchema>;
    const ResolverHashes = asDataType<ResolverHashes>(resolverHashesSchema);
    const resolverHashesData = Data.from(
      Data.to(
        resolvers.map(({ spendingScriptHash }) => spendingScriptHash),
        ResolverHashes,
      ),
    );

    const boundary = yield* tryBuild(
      "Failed to build validation-trace boundary validator",
      () =>
        makeSpendingValidator(
          network,
          applyBlueprintParams(blueprint, validationTraceTitles.boundary, [
            resolverHashesData,
            award.spendingScriptHash,
            threadPolicyId,
            threadExpiry.withdrawalScriptHash,
          ]),
        ),
    );
    const timeout = yield* tryBuild(
      "Failed to build validation-trace timeout validator",
      () =>
        makeSpendingValidator(
          network,
          applyBlueprintParams(blueprint, validationTraceTitles.timeout, [
            threadPolicyId,
            threadExpiry.withdrawalScriptHash,
          ]),
        ),
    );
    const game = yield* tryBuild(
      "Failed to build validation-trace midpoint game validator",
      () =>
        makeSpendingValidator(
          network,
          applyBlueprintParams(blueprint, validationTraceTitles.game, [
            boundary.spendingScriptHash,
            timeout.spendingScriptHash,
            threadPolicyId,
            threadExpiry.withdrawalScriptHash,
          ]),
        ),
    );
    const source = yield* tryBuild(
      "Failed to build validation-trace source validator",
      () =>
        makeSpendingValidator(
          network,
          applyBlueprintParams(blueprint, validationTraceTitles.source, [
            caseValidator.spendingScriptHash,
            disputeBond.spendingScriptHash,
            disputeBondLovelace,
            computationThread.policyId,
            protocolParamsPolicyId,
          ]),
        ),
    );
    const dispute = yield* tryBuild(
      "Failed to build validation-trace dispute opener",
      () =>
        makeSpendingValidator(
          network,
          applyBlueprintParams(blueprint, validationTraceTitles.dispute, [
            source.spendingScriptHash,
            computationThread.policyId,
            hubOraclePolicyId,
          ]),
        ),
    );

    const steps: [typeof dispute, ...(typeof dispute)[]] = [
      dispute,
      source,
      game,
      boundary,
      timeout,
      award,
      proofItem,
      ...semanticResolvers,
      sharedItem.traversalNormalizer,
      sharedItem.outerNormalizer,
      sharedItem.sourceAuthenticator,
      ...sharedItem.executors,
      sharedItem.settlement,
      ...Object.values(cekContextStages),
      cekContextItemStages.entry,
      cekContextItemStages.settlement,
      ...Object.values(canonicalDecodeItemStages),
      ...prepareResolvers,
    ];
    if (steps.length !== VALIDATION_TRACE_DISPUTE_STEP_COUNT) {
      return yield* Effect.fail(
        new Error(
          `Validation-trace dispute composed ${steps.length.toString()} deployed steps, ` +
            `expected VALIDATION_TRACE_DISPUTE_STEP_COUNT=${VALIDATION_TRACE_DISPUTE_STEP_COUNT.toString()}`,
        ),
      );
    }
    return {
      firstStep: dispute,
      steps,
      opener: dispute,
      source,
      game,
      boundary,
      timeout,
      award,
      disputeBond,
      case: caseValidator,
      caseConfig,
      threadExpiry,
      proofItem,
      cekCoreStages,
      cekContextStages,
      cekContextItemStages,
      canonicalDecodePrepare: prepareResolvers[0],
      canonicalDecodeItemStages,
      scriptSourcesStageOneRedeemerStages,
      prepareResolvers,
      semanticResolvers,
      yields,
      resolvers,
    };
  });
