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
    const scriptSourcesStageTwoAdvance = yield* tryBuild(
      "Failed to build ScriptSources stage_two_advance yield",
      () =>
        makeWithdrawalValidator(
          applyHolder(
            validationTraceTitles.yields.scriptSourcesStageTwoAdvance,
            [
              [
                builtSemanticResolvers[
                  semanticTitles.indexOf(
                    validationTraceTitles.semantics.scriptSourcesNonOutput,
                  )
                ]!.spendingScriptHash,
              ],
            ],
          ),
        ),
    );
    const scriptSourcesStageThreeReplay = yield* tryBuild(
      "Failed to build ScriptSources stage_three_replay yield",
      () =>
        makeWithdrawalValidator(
          applyHolder(
            validationTraceTitles.yields.scriptSourcesStageThreeReplay,
            [
              [
                builtSemanticResolvers[
                  semanticTitles.indexOf(
                    validationTraceTitles.semantics.scriptSourcesNonOutput,
                  )
                ]!.spendingScriptHash,
              ],
            ],
          ),
        ),
    );
    const scriptSourcesStageThreeFinish = yield* tryBuild(
      "Failed to build ScriptSources stage_three_finish yield",
      () =>
        makeWithdrawalValidator(
          applyHolder(
            validationTraceTitles.yields.scriptSourcesStageThreeFinish,
            [
              [
                builtSemanticResolvers[
                  semanticTitles.indexOf(
                    validationTraceTitles.semantics.scriptSourcesNonOutput,
                  )
                ]!.spendingScriptHash,
              ],
            ],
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
              [
                builtSemanticResolvers[
                  semanticTitles.indexOf(
                    validationTraceTitles.semantics.scriptSourcesNonOutput,
                  )
                ]!.spendingScriptHash,
              ],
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
            [
              [
                builtSemanticResolvers[
                  semanticTitles.indexOf(
                    validationTraceTitles.semantics.scriptSourcesNonOutput,
                  )
                ]!.spendingScriptHash,
              ],
            ],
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
              [
                builtSemanticResolvers[
                  semanticTitles.indexOf(
                    validationTraceTitles.semantics.scriptSourcesNonOutput,
                  )
                ]!.spendingScriptHash,
              ],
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
            [
              [
                builtSemanticResolvers[
                  semanticTitles.indexOf(
                    validationTraceTitles.semantics.scriptSourcesNonOutput,
                  )
                ]!.spendingScriptHash,
              ],
            ],
          ),
        ),
    );
    const scriptSourcesStageSixFinish = yield* tryBuild(
      "Failed to build ScriptSources stage_six_finish yield",
      () =>
        makeWithdrawalValidator(
          applyHolder(
            validationTraceTitles.yields.scriptSourcesStageSixFinish,
            [
              [
                builtSemanticResolvers[
                  semanticTitles.indexOf(
                    validationTraceTitles.semantics.scriptSourcesNonOutput,
                  )
                ]!.spendingScriptHash,
              ],
            ],
          ),
        ),
    );
    const scriptSourcesObserverItem = yield* tryBuild(
      "Failed to build observer yield",
      () =>
        makeWithdrawalValidator(
          applyHolder(validationTraceTitles.yields.scriptSourcesObserverItem, [
            builtSemanticResolvers[
              semanticTitles.indexOf(
                validationTraceTitles.semantics.scriptSourcesStageSevenObserver,
              )
            ]!.spendingScriptHash,
            fieldPreimageCertificatePolicyId,
          ]),
        ),
    );
    const scriptSourcesObserverBound = yield* tryBuild(
      "Failed to build observer yield",
      () =>
        makeWithdrawalValidator(
          applyHolder(validationTraceTitles.yields.scriptSourcesObserverBound, [
            builtSemanticResolvers[
              semanticTitles.indexOf(
                validationTraceTitles.semantics.scriptSourcesStageSevenObserver,
              )
            ]!.spendingScriptHash,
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
                builtSemanticResolvers[
                  semanticTitles.indexOf(
                    validationTraceTitles.semantics.scriptSourcesStageTenMatch,
                  )
                ]!.spendingScriptHash,
                builtSemanticResolvers[
                  semanticTitles.indexOf(
                    validationTraceTitles.semantics
                      .scriptSourcesStageTenMismatch,
                  )
                ]!.spendingScriptHash,
                builtSemanticResolvers[
                  semanticTitles.indexOf(
                    validationTraceTitles.semantics
                      .scriptSourcesStageTwelveRedeemer,
                  )
                ]!.spendingScriptHash,
              ],
            ],
          ),
        ),
    );
    const stepDispatcherHashes = [
      builtSemanticResolvers[
        semanticTitles.indexOf(
          validationTraceTitles.semantics.scriptSourcesOutputProofStep,
        )
      ]!.spendingScriptHash,
      builtSemanticResolvers[
        semanticTitles.indexOf(
          validationTraceTitles.semantics.resolveInputsMembershipStep,
        )
      ]!.spendingScriptHash,
    ];
    const finalizeDispatcherHashes = [
      builtSemanticResolvers[
        semanticTitles.indexOf(
          validationTraceTitles.semantics.scriptSourcesOutputProofFinalize,
        )
      ]!.spendingScriptHash,
      builtSemanticResolvers[
        semanticTitles.indexOf(
          validationTraceTitles.semantics.resolveInputsMembershipFinalize,
        )
      ]!.spendingScriptHash,
    ];
    const ledgerOutputProofStructure = yield* tryBuild(
      "Failed to build ledger-output-proof structure yield",
      () =>
        makeWithdrawalValidator(
          applyHolder(validationTraceTitles.yields.ledgerOutputProofStructure, [
            stepDispatcherHashes,
          ]),
        ),
    );
    const ledgerOutputProofValue = yield* tryBuild(
      "Failed to build ledger-output-proof value yield",
      () =>
        makeWithdrawalValidator(
          applyHolder(validationTraceTitles.yields.ledgerOutputProofValue, [
            stepDispatcherHashes,
          ]),
        ),
    );
    const ledgerOutputProofDatumFoldMap = yield* tryBuild(
      "Failed to build ledger-output-proof datum fold-map yield",
      () =>
        makeWithdrawalValidator(
          applyHolder(
            validationTraceTitles.yields.ledgerOutputProofDatumFoldMap,
            [stepDispatcherHashes],
          ),
        ),
    );
    const ledgerOutputProofDatumFinalizeFrame = yield* tryBuild(
      "Failed to build ledger-output-proof datum finalize-frame yield",
      () =>
        makeWithdrawalValidator(
          applyHolder(
            validationTraceTitles.yields.ledgerOutputProofDatumFinalizeFrame,
            [stepDispatcherHashes],
          ),
        ),
    );
    const ledgerOutputProofDatumHeadScalar = yield* tryBuild(
      "Failed to build ledger-output-proof datum head-scalar yield",
      () =>
        makeWithdrawalValidator(
          applyHolder(
            validationTraceTitles.yields.ledgerOutputProofDatumHeadScalar,
            [stepDispatcherHashes],
          ),
        ),
    );
    const ledgerOutputProofDatumAttachInteger = yield* tryBuild(
      "Failed to build ledger-output-proof datum attach-integer yield",
      () =>
        makeWithdrawalValidator(
          applyHolder(
            validationTraceTitles.yields.ledgerOutputProofDatumAttachInteger,
            [stepDispatcherHashes],
          ),
        ),
    );
    const ledgerOutputProofDatumFoldList = yield* tryBuild(
      "Failed to build ledger-output-proof datum fold-list yield",
      () =>
        makeWithdrawalValidator(
          applyHolder(
            validationTraceTitles.yields.ledgerOutputProofDatumFoldList,
            [stepDispatcherHashes],
          ),
        ),
    );
    const ledgerOutputProofDatumAdvanceInteger = yield* tryBuild(
      "Failed to build ledger-output-proof datum advance-integer yield",
      () =>
        makeWithdrawalValidator(
          applyHolder(
            validationTraceTitles.yields.ledgerOutputProofDatumAdvanceInteger,
            [stepDispatcherHashes],
          ),
        ),
    );
    const ledgerOutputProofReferenceScript = yield* tryBuild(
      "Failed to build ledger-output-proof reference-script yield",
      () =>
        makeWithdrawalValidator(
          applyHolder(
            validationTraceTitles.yields.ledgerOutputProofReferenceScript,
            [stepDispatcherHashes],
          ),
        ),
    );
    const ledgerOutputProofScriptHash = yield* tryBuild(
      "Failed to build ledger-output-proof script-hash yield",
      () =>
        makeWithdrawalValidator(
          applyHolder(
            validationTraceTitles.yields.ledgerOutputProofScriptHash,
            [stepDispatcherHashes],
          ),
        ),
    );
    const ledgerOutputProofNativeScript = yield* tryBuild(
      "Failed to build ledger-output-proof native-script yield",
      () =>
        makeWithdrawalValidator(
          applyHolder(
            validationTraceTitles.yields.ledgerOutputProofNativeScript,
            [stepDispatcherHashes],
          ),
        ),
    );
    const ledgerOutputProofStructureAssets = yield* tryBuild(
      "Failed to build ledger-output-proof structure assets yield",
      () =>
        makeWithdrawalValidator(
          applyHolder(
            validationTraceTitles.yields.ledgerOutputProofStructureAssets,
            [stepDispatcherHashes],
          ),
        ),
    );
    const ledgerOutputProofStructureOptional = yield* tryBuild(
      "Failed to build ledger-output-proof structure optional yield",
      () =>
        makeWithdrawalValidator(
          applyHolder(
            validationTraceTitles.yields.ledgerOutputProofStructureOptional,
            [stepDispatcherHashes],
          ),
        ),
    );
    const ledgerOutputProofStructureFinish = yield* tryBuild(
      "Failed to build ledger-output-proof structure finish yield",
      () =>
        makeWithdrawalValidator(
          applyHolder(
            validationTraceTitles.yields.ledgerOutputProofStructureFinish,
            [stepDispatcherHashes],
          ),
        ),
    );
    const ledgerOutputProofDatumHeadSequence = yield* tryBuild(
      "Failed to build ledger-output-proof datum head-sequence yield",
      () =>
        makeWithdrawalValidator(
          applyHolder(
            validationTraceTitles.yields.ledgerOutputProofDatumHeadSequence,
            [stepDispatcherHashes],
          ),
        ),
    );
    const ledgerOutputProofDatumHeadMap = yield* tryBuild(
      "Failed to build ledger-output-proof datum head-map yield",
      () =>
        makeWithdrawalValidator(
          applyHolder(
            validationTraceTitles.yields.ledgerOutputProofDatumHeadMap,
            [stepDispatcherHashes],
          ),
        ),
    );
    const ledgerOutputProofDatumHeadLargeConstructor = yield* tryBuild(
      "Failed to build ledger-output-proof datum head-large-constructor yield",
      () =>
        makeWithdrawalValidator(
          applyHolder(
            validationTraceTitles.yields
              .ledgerOutputProofDatumHeadLargeConstructor,
            [stepDispatcherHashes],
          ),
        ),
    );
    const ledgerOutputProofDatumAttachBytes = yield* tryBuild(
      "Failed to build ledger-output-proof datum attach-bytes yield",
      () =>
        makeWithdrawalValidator(
          applyHolder(
            validationTraceTitles.yields.ledgerOutputProofDatumAttachBytes,
            [stepDispatcherHashes],
          ),
        ),
    );
    const ledgerOutputProofDatumAdvanceBytes = yield* tryBuild(
      "Failed to build ledger-output-proof datum advance-bytes yield",
      () =>
        makeWithdrawalValidator(
          applyHolder(
            validationTraceTitles.yields.ledgerOutputProofDatumAdvanceBytes,
            [stepDispatcherHashes],
          ),
        ),
    );
    const ledgerOutputProofDatumFinish = yield* tryBuild(
      "Failed to build ledger-output-proof datum finish yield",
      () =>
        makeWithdrawalValidator(
          applyHolder(
            validationTraceTitles.yields.ledgerOutputProofDatumFinish,
            [stepDispatcherHashes],
          ),
        ),
    );
    const ledgerOutputProofDatumLargeConstructor = yield* tryBuild(
      "Failed to build ledger-output-proof datum large-constructor yield",
      () =>
        makeWithdrawalValidator(
          applyHolder(
            validationTraceTitles.yields.ledgerOutputProofDatumLargeConstructor,
            [stepDispatcherHashes],
          ),
        ),
    );
    const ledgerOutputProofDatumLargeFields = yield* tryBuild(
      "Failed to build ledger-output-proof datum large-fields yield",
      () =>
        makeWithdrawalValidator(
          applyHolder(
            validationTraceTitles.yields.ledgerOutputProofDatumLargeFields,
            [stepDispatcherHashes],
          ),
        ),
    );
    const ledgerOutputProofDatumClose = yield* tryBuild(
      "Failed to build ledger-output-proof datum close yield",
      () =>
        makeWithdrawalValidator(
          applyHolder(
            validationTraceTitles.yields.ledgerOutputProofDatumClose,
            [stepDispatcherHashes],
          ),
        ),
    );
    const ledgerOutputProofSpan = yield* tryBuild(
      "Failed to build ledger-output-proof span yield",
      () =>
        makeWithdrawalValidator(
          applyHolder(validationTraceTitles.yields.ledgerOutputProofSpan, [
            stepDispatcherHashes,
          ]),
        ),
    );
    const ledgerOutputProofScalarInteger = yield* tryBuild(
      "Failed to build ledger-output-proof scalar-integer yield",
      () =>
        makeWithdrawalValidator(
          applyHolder(
            validationTraceTitles.yields.ledgerOutputProofScalarInteger,
            [stepDispatcherHashes],
          ),
        ),
    );
    const ledgerOutputProofScalarBytes = yield* tryBuild(
      "Failed to build ledger-output-proof scalar-bytes yield",
      () =>
        makeWithdrawalValidator(
          applyHolder(
            validationTraceTitles.yields.ledgerOutputProofScalarBytes,
            [stepDispatcherHashes],
          ),
        ),
    );
    const ledgerOutputDescriptorScanFacts = yield* tryBuild(
      "Failed to build ledger-output-descriptor scan-facts yield",
      () =>
        makeWithdrawalValidator(
          applyHolder(
            validationTraceTitles.yields.ledgerOutputDescriptorScanFacts,
            [finalizeDispatcherHashes],
          ),
        ),
    );
    const ledgerOutputDescriptorReferenceScript = yield* tryBuild(
      "Failed to build ledger-output-descriptor reference-script yield",
      () =>
        makeWithdrawalValidator(
          applyHolder(
            validationTraceTitles.yields.ledgerOutputDescriptorReferenceScript,
            [finalizeDispatcherHashes],
          ),
        ),
    );
    const ledgerOutputDescriptorDatumSummary = yield* tryBuild(
      "Failed to build ledger-output-descriptor datum-summary yield",
      () =>
        makeWithdrawalValidator(
          applyHolder(
            validationTraceTitles.yields.ledgerOutputDescriptorDatumSummary,
            [finalizeDispatcherHashes],
          ),
        ),
    );
    const ledgerOutputDescriptorValueSummary = yield* tryBuild(
      "Failed to build ledger-output-descriptor value-summary yield",
      () =>
        makeWithdrawalValidator(
          applyHolder(
            validationTraceTitles.yields.ledgerOutputDescriptorValueSummary,
            [finalizeDispatcherHashes],
          ),
        ),
    );
    const phaseANativeItemNative = yield* tryBuild(
      "Failed to build phase-A item native yield",
      () =>
        makeWithdrawalValidator(
          applyHolder(validationTraceTitles.yields.phaseANativeItemNative, [
            builtSemanticResolvers[
              semanticTitles.indexOf(
                validationTraceTitles.semantics.phaseANativeScriptsItem,
              )
            ]!.spendingScriptHash,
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
            builtSemanticResolvers[
              semanticTitles.indexOf(
                validationTraceTitles.semantics.phaseANativeScriptsItem,
              )
            ]!.spendingScriptHash,
            award.spendingScriptHash,
            fieldPreimageCertificatePolicyId,
            fieldGrammarCertificatePolicyId,
          ]),
        ),
    );
    const selectionDispatcherHash =
      builtSemanticResolvers[
        semanticTitles.indexOf(
          validationTraceTitles.semantics.cekExecutionSelection,
        )
      ]!.spendingScriptHash;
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
            builtSemanticResolvers[
              semanticTitles.indexOf(
                validationTraceTitles.semantics.valueAndMintReplayAsset,
              )
            ]!.spendingScriptHash,
            builtSemanticResolvers[
              semanticTitles.indexOf(
                validationTraceTitles.semantics.valueAndMintOutputAsset,
              )
            ]!.spendingScriptHash,
            builtSemanticResolvers[
              semanticTitles.indexOf(
                validationTraceTitles.semantics.valueAndMintMintAsset,
              )
            ]!.spendingScriptHash,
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
