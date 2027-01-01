import { type Data } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import {
  type AuthenticatedValidator,
  type SpendingValidator,
} from "../../../common.js";
import { makeWithdrawalValidator, tryBuild } from "../blueprint.js";
import { type ValidationTraceDisputeFaultProofContracts } from "./validation-trace-dispute.types.js";
import { VALIDATION_TRACE_DISPUTE_FAULT_PROOF_TITLES as validationTraceTitles } from "./validation-trace-dispute.validation-trace-dispute-fault-proof-titles.js";

/**
 * The withdraw-zero scripts the semantic resolvers yield to. Each one takes
 * the hashes of the resolvers that may call it, so they are built after
 * `builtSemanticResolvers`, which is in the order of `semanticTitles`.
 */
export const buildValidationTraceYields = ({
  applyHolder,
  semanticTitles,
  builtSemanticResolvers,
  award,
  fieldPreimageCertificatePolicyId,
  fieldGrammarCertificatePolicyId,
  scriptDecodePolicyId,
}: {
  readonly applyHolder: (title: string, params: readonly Data[]) => string;
  readonly semanticTitles: readonly string[];
  readonly builtSemanticResolvers: readonly SpendingValidator[];
  readonly award: AuthenticatedValidator;
  readonly fieldPreimageCertificatePolicyId: string;
  readonly fieldGrammarCertificatePolicyId: string;
  readonly scriptDecodePolicyId: string;
}): Effect.Effect<
  ValidationTraceDisputeFaultProofContracts["validationTraceDispute"]["yields"],
  Error
> =>
  Effect.gen(function* () {
    const semanticHash = (
      key: keyof typeof validationTraceTitles.semantics,
    ): string =>
      builtSemanticResolvers[
        semanticTitles.indexOf(validationTraceTitles.semantics[key])
      ]!.spendingScriptHash;
    const scriptSourcesStageTwoAdvance = yield* tryBuild(
      "Failed to build ScriptSources stage_two_advance yield",
      () =>
        makeWithdrawalValidator(
          applyHolder(
            validationTraceTitles.yields.scriptSourcesStageTwoAdvance,
            [[semanticHash("scriptSourcesNonOutput")]],
          ),
        ),
    );
    const scriptSourcesStageThreeReplay = yield* tryBuild(
      "Failed to build ScriptSources stage_three_replay yield",
      () =>
        makeWithdrawalValidator(
          applyHolder(
            validationTraceTitles.yields.scriptSourcesStageThreeReplay,
            [[semanticHash("scriptSourcesNonOutput")]],
          ),
        ),
    );
    const scriptSourcesStageThreeFinish = yield* tryBuild(
      "Failed to build ScriptSources stage_three_finish yield",
      () =>
        makeWithdrawalValidator(
          applyHolder(
            validationTraceTitles.yields.scriptSourcesStageThreeFinish,
            [[semanticHash("scriptSourcesNonOutput")]],
          ),
        ),
    );
    const scriptSourcesStageFourBegin = yield* tryBuild(
      "Failed to build ScriptSources stage_four_begin yield",
      () =>
        makeWithdrawalValidator(
          applyHolder(
            validationTraceTitles.yields.scriptSourcesStageFourBegin,
            [
              [semanticHash("scriptSourcesNonOutput")],
              fieldPreimageCertificatePolicyId,
              fieldGrammarCertificatePolicyId,
            ],
          ),
        ),
    );
    const scriptSourcesStageFourFinish = yield* tryBuild(
      "Failed to build ScriptSources stage_four_finish yield",
      () =>
        makeWithdrawalValidator(
          applyHolder(
            validationTraceTitles.yields.scriptSourcesStageFourFinish,
            [[semanticHash("scriptSourcesNonOutput")]],
          ),
        ),
    );
    const scriptSourcesStageSixBeginPolicy = yield* tryBuild(
      "Failed to build ScriptSources stage_six_begin_policy yield",
      () =>
        makeWithdrawalValidator(
          applyHolder(
            validationTraceTitles.yields.scriptSourcesStageSixBeginPolicy,
            [
              [semanticHash("scriptSourcesNonOutput")],
              fieldPreimageCertificatePolicyId,
              fieldGrammarCertificatePolicyId,
            ],
          ),
        ),
    );
    const scriptSourcesStageSixFoldAsset = yield* tryBuild(
      "Failed to build ScriptSources stage_six_fold_asset yield",
      () =>
        makeWithdrawalValidator(
          applyHolder(
            validationTraceTitles.yields.scriptSourcesStageSixFoldAsset,
            [[semanticHash("scriptSourcesNonOutput")]],
          ),
        ),
    );
    const scriptSourcesStageSixFinish = yield* tryBuild(
      "Failed to build ScriptSources stage_six_finish yield",
      () =>
        makeWithdrawalValidator(
          applyHolder(
            validationTraceTitles.yields.scriptSourcesStageSixFinish,
            [[semanticHash("scriptSourcesNonOutput")]],
          ),
        ),
    );
    const scriptSourcesObserverItem = yield* tryBuild(
      "Failed to build observer yield",
      () =>
        makeWithdrawalValidator(
          applyHolder(validationTraceTitles.yields.scriptSourcesObserverItem, [
            semanticHash("scriptSourcesStageSevenObserver"),
            fieldPreimageCertificatePolicyId,
          ]),
        ),
    );
    const scriptSourcesObserverBound = yield* tryBuild(
      "Failed to build observer yield",
      () =>
        makeWithdrawalValidator(
          applyHolder(validationTraceTitles.yields.scriptSourcesObserverBound, [
            semanticHash("scriptSourcesStageSevenObserver"),
          ]),
        ),
    );
    const scriptSourcesRedeemerDescriptor = yield* tryBuild(
      "Failed to build redeemer descriptor yield",
      () =>
        makeWithdrawalValidator(
          applyHolder(
            validationTraceTitles.yields.scriptSourcesRedeemerDescriptor,
            [
              [
                semanticHash("scriptSourcesStageTenMatch"),
                semanticHash("scriptSourcesStageTenMismatch"),
                semanticHash("scriptSourcesStageTwelveRedeemer"),
              ],
            ],
          ),
        ),
    );
    const stepDispatcherHashes = [
      semanticHash("scriptSourcesOutputProofStep"),
      semanticHash("resolveInputsMembershipStep"),
    ];
    const finalizeDispatcherHashes = [
      semanticHash("scriptSourcesOutputProofFinalize"),
      semanticHash("resolveInputsMembershipFinalize"),
    ];
    const buildYield = (
      message: string,
      key: keyof typeof validationTraceTitles.yields,
      params: readonly Data[],
    ) =>
      tryBuild(message, () =>
        makeWithdrawalValidator(
          applyHolder(validationTraceTitles.yields[key], params),
        ),
      );
    const ledgerOutputProofStructure = yield* buildYield(
      "Failed to build ledger-output-proof structure yield",
      "ledgerOutputProofStructure",
      [stepDispatcherHashes],
    );
    const ledgerOutputProofValue = yield* buildYield(
      "Failed to build ledger-output-proof value yield",
      "ledgerOutputProofValue",
      [stepDispatcherHashes],
    );
    const ledgerOutputProofDatumFoldMap = yield* buildYield(
      "Failed to build ledger-output-proof datum fold-map yield",
      "ledgerOutputProofDatumFoldMap",
      [stepDispatcherHashes],
    );
    const ledgerOutputProofDatumFinalizeFrame = yield* buildYield(
      "Failed to build ledger-output-proof datum finalize-frame yield",
      "ledgerOutputProofDatumFinalizeFrame",
      [stepDispatcherHashes],
    );
    const ledgerOutputProofDatumHeadScalar = yield* buildYield(
      "Failed to build ledger-output-proof datum head-scalar yield",
      "ledgerOutputProofDatumHeadScalar",
      [stepDispatcherHashes],
    );
    const ledgerOutputProofDatumAttachInteger = yield* buildYield(
      "Failed to build ledger-output-proof datum attach-integer yield",
      "ledgerOutputProofDatumAttachInteger",
      [stepDispatcherHashes],
    );
    const ledgerOutputProofDatumFoldList = yield* buildYield(
      "Failed to build ledger-output-proof datum fold-list yield",
      "ledgerOutputProofDatumFoldList",
      [stepDispatcherHashes],
    );
    const ledgerOutputProofDatumAdvanceInteger = yield* buildYield(
      "Failed to build ledger-output-proof datum advance-integer yield",
      "ledgerOutputProofDatumAdvanceInteger",
      [stepDispatcherHashes],
    );
    const ledgerOutputProofReferenceScript = yield* buildYield(
      "Failed to build ledger-output-proof reference-script yield",
      "ledgerOutputProofReferenceScript",
      [stepDispatcherHashes],
    );
    const ledgerOutputProofScriptHash = yield* buildYield(
      "Failed to build ledger-output-proof script-hash yield",
      "ledgerOutputProofScriptHash",
      [stepDispatcherHashes],
    );
    const ledgerOutputProofNativeScript = yield* buildYield(
      "Failed to build ledger-output-proof native-script yield",
      "ledgerOutputProofNativeScript",
      [stepDispatcherHashes],
    );
    const ledgerOutputProofStructureAssets = yield* buildYield(
      "Failed to build ledger-output-proof structure assets yield",
      "ledgerOutputProofStructureAssets",
      [stepDispatcherHashes],
    );
    const ledgerOutputProofStructureOptional = yield* buildYield(
      "Failed to build ledger-output-proof structure optional yield",
      "ledgerOutputProofStructureOptional",
      [stepDispatcherHashes],
    );
    const ledgerOutputProofStructureFinish = yield* buildYield(
      "Failed to build ledger-output-proof structure finish yield",
      "ledgerOutputProofStructureFinish",
      [stepDispatcherHashes],
    );
    const ledgerOutputProofDatumHeadSequence = yield* buildYield(
      "Failed to build ledger-output-proof datum head-sequence yield",
      "ledgerOutputProofDatumHeadSequence",
      [stepDispatcherHashes],
    );
    const ledgerOutputProofDatumHeadMap = yield* buildYield(
      "Failed to build ledger-output-proof datum head-map yield",
      "ledgerOutputProofDatumHeadMap",
      [stepDispatcherHashes],
    );
    const ledgerOutputProofDatumHeadLargeConstructor = yield* buildYield(
      "Failed to build ledger-output-proof datum head-large-constructor yield",
      "ledgerOutputProofDatumHeadLargeConstructor",
      [stepDispatcherHashes],
    );
    const ledgerOutputProofDatumAttachBytes = yield* buildYield(
      "Failed to build ledger-output-proof datum attach-bytes yield",
      "ledgerOutputProofDatumAttachBytes",
      [stepDispatcherHashes],
    );
    const ledgerOutputProofDatumAdvanceBytes = yield* buildYield(
      "Failed to build ledger-output-proof datum advance-bytes yield",
      "ledgerOutputProofDatumAdvanceBytes",
      [stepDispatcherHashes],
    );
    const ledgerOutputProofDatumFinish = yield* buildYield(
      "Failed to build ledger-output-proof datum finish yield",
      "ledgerOutputProofDatumFinish",
      [stepDispatcherHashes],
    );
    const ledgerOutputProofDatumLargeConstructor = yield* buildYield(
      "Failed to build ledger-output-proof datum large-constructor yield",
      "ledgerOutputProofDatumLargeConstructor",
      [stepDispatcherHashes],
    );
    const ledgerOutputProofDatumLargeFields = yield* buildYield(
      "Failed to build ledger-output-proof datum large-fields yield",
      "ledgerOutputProofDatumLargeFields",
      [stepDispatcherHashes],
    );
    const ledgerOutputProofDatumClose = yield* buildYield(
      "Failed to build ledger-output-proof datum close yield",
      "ledgerOutputProofDatumClose",
      [stepDispatcherHashes],
    );
    const ledgerOutputProofSpan = yield* buildYield(
      "Failed to build ledger-output-proof span yield",
      "ledgerOutputProofSpan",
      [stepDispatcherHashes],
    );
    const ledgerOutputProofScalarInteger = yield* buildYield(
      "Failed to build ledger-output-proof scalar-integer yield",
      "ledgerOutputProofScalarInteger",
      [stepDispatcherHashes],
    );
    const ledgerOutputProofScalarBytes = yield* buildYield(
      "Failed to build ledger-output-proof scalar-bytes yield",
      "ledgerOutputProofScalarBytes",
      [stepDispatcherHashes],
    );
    const ledgerOutputDescriptorScanFacts = yield* buildYield(
      "Failed to build ledger-output-descriptor scan-facts yield",
      "ledgerOutputDescriptorScanFacts",
      [finalizeDispatcherHashes],
    );
    const ledgerOutputDescriptorReferenceScript = yield* buildYield(
      "Failed to build ledger-output-descriptor reference-script yield",
      "ledgerOutputDescriptorReferenceScript",
      [finalizeDispatcherHashes],
    );
    const ledgerOutputDescriptorDatumSummary = yield* buildYield(
      "Failed to build ledger-output-descriptor datum-summary yield",
      "ledgerOutputDescriptorDatumSummary",
      [finalizeDispatcherHashes],
    );
    const ledgerOutputDescriptorValueSummary = yield* buildYield(
      "Failed to build ledger-output-descriptor value-summary yield",
      "ledgerOutputDescriptorValueSummary",
      [finalizeDispatcherHashes],
    );
    const phaseANativeItemNative = yield* tryBuild(
      "Failed to build phase-A item native yield",
      () =>
        makeWithdrawalValidator(
          applyHolder(validationTraceTitles.yields.phaseANativeItemNative, [
            semanticHash("phaseANativeScriptsItem"),
            award.spendingScriptHash,
            fieldPreimageCertificatePolicyId,
            fieldGrammarCertificatePolicyId,
          ]),
        ),
    );
    const phaseANativeItemForeign = yield* tryBuild(
      "Failed to build phase-A item foreign yield",
      () =>
        makeWithdrawalValidator(
          applyHolder(validationTraceTitles.yields.phaseANativeItemForeign, [
            semanticHash("phaseANativeScriptsItem"),
            award.spendingScriptHash,
            fieldPreimageCertificatePolicyId,
            fieldGrammarCertificatePolicyId,
          ]),
        ),
    );
    const selectionDispatcherHash = semanticHash("cekExecutionSelection");
    const cekSelectionAuthenticate = yield* tryBuild(
      "Failed to build CEK selection authenticate yield",
      () =>
        makeWithdrawalValidator(
          applyHolder(validationTraceTitles.yields.cekSelectionAuthenticate, [
            selectionDispatcherHash,
          ]),
        ),
    );
    const cekSelectionSuccessor = yield* tryBuild(
      "Failed to build CEK selection successor yield",
      () =>
        makeWithdrawalValidator(
          applyHolder(validationTraceTitles.yields.cekSelectionSuccessor, [
            selectionDispatcherHash,
            scriptDecodePolicyId,
          ]),
        ),
    );
    const valueAndMintAssetFold = yield* tryBuild(
      "Failed to build validation-trace asset-fold yield",
      () =>
        makeWithdrawalValidator(
          applyHolder(validationTraceTitles.yields.valueAndMintAssetFold, [
            semanticHash("valueAndMintReplayAsset"),
            semanticHash("valueAndMintOutputAsset"),
            semanticHash("valueAndMintMintAsset"),
          ]),
        ),
    );
    return {
      scriptSourcesStageTwoAdvance,
      scriptSourcesStageThreeReplay,
      scriptSourcesStageThreeFinish,
      scriptSourcesStageFourBegin,
      scriptSourcesStageFourFinish,
      scriptSourcesStageSixBeginPolicy,
      scriptSourcesStageSixFoldAsset,
      scriptSourcesStageSixFinish,
      scriptSourcesObserverItem,
      scriptSourcesObserverBound,
      scriptSourcesRedeemerDescriptor,
      ledgerOutputProofStructure,
      ledgerOutputProofValue,
      ledgerOutputProofDatumFoldMap,
      ledgerOutputProofDatumFinalizeFrame,
      ledgerOutputProofDatumHeadScalar,
      ledgerOutputProofDatumAttachInteger,
      ledgerOutputProofDatumFoldList,
      ledgerOutputProofDatumAdvanceInteger,
      ledgerOutputProofReferenceScript,
      ledgerOutputProofScriptHash,
      ledgerOutputProofNativeScript,
      ledgerOutputProofStructureAssets,
      ledgerOutputProofStructureOptional,
      ledgerOutputProofStructureFinish,
      ledgerOutputProofDatumHeadSequence,
      ledgerOutputProofDatumHeadMap,
      ledgerOutputProofDatumHeadLargeConstructor,
      ledgerOutputProofDatumAttachBytes,
      ledgerOutputProofDatumAdvanceBytes,
      ledgerOutputProofDatumFinish,
      ledgerOutputProofDatumLargeConstructor,
      ledgerOutputProofDatumLargeFields,
      ledgerOutputProofDatumClose,
      ledgerOutputProofSpan,
      ledgerOutputProofScalarInteger,
      ledgerOutputProofScalarBytes,
      ledgerOutputDescriptorScanFacts,
      ledgerOutputDescriptorReferenceScript,
      ledgerOutputDescriptorDatumSummary,
      ledgerOutputDescriptorValueSummary,
      phaseANativeItemNative,
      phaseANativeItemForeign,
      valueAndMintAssetFold,
      cekSelectionAuthenticate,
      cekSelectionSuccessor,
    };
  });
