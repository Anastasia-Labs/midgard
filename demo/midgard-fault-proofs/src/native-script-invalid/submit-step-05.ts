import {
  buildMidgardBoundedItem,
  decodeMidgardVersionedScript,
} from "@al-ft/midgard-core";
import { asDataType } from "@al-ft/midgard-core/lucid-data";
import {
  requireInputIndex,
  requireOwnSpendPurpose,
  requireUniqueOutputIndex,
} from "@al-ft/midgard-sdk/core";
import {
  NativeScriptInvalidStep05DatumSchema,
  NativeScriptInvalidStep05SpendRedeemerSchema,
} from "@al-ft/midgard-sdk/fraud-proof";
import {
  type BuildTxWithRedeemer,
  Data,
  type LucidEvolution,
  type UTxO,
} from "@lucid-evolution/lucid";

import {
  linearFaultStepLabel,
  requireLinearFaultReferenceScript,
  requireLinearFaultStepState,
  requireLinearFaultThreadUtxo,
} from "../linear-fault-family.js";
import { buildLinearFaultFinalize } from "../linear-fault-finalize.js";
import { buildLinearFaultContinue } from "../linear-fault-submit.js";
import type { ResolvedProverSigner } from "../runtime.js";
import { transactionExUnits } from "../script-decode/submit.js";
import { computationThreadOutputPredicate } from "../tx-layout.js";
import type { FaultProofWitnessReferenceScripts } from "../witness-reference-scripts.js";
import {
  NATIVE_SCRIPT_INVALID_CATEGORY_LABEL as FAMILY,
  type NativeScriptInvalidContracts,
} from "./contracts.js";
import {
  nativeEvaluationStateFields,
  nativeScriptInvalidEvaluatePage,
  nativeScriptInvalidEvaluatePositionOf,
} from "./evidence-machine.native-script-invalid-eval.js";
import {
  NATIVE_SCRIPT_INVALID_NODE_BATCH,
  nativeScriptInvalidSignerSet,
} from "./evidence-machine.native-script-invalid-signer-set.js";

type State = NonNullable<
  Data.Static<typeof NativeScriptInvalidStep05DatumSchema>["data"]
>;
type Datum = Data.Static<typeof NativeScriptInvalidStep05DatumSchema>;
const Datum = asDataType<Datum>(NativeScriptInvalidStep05DatumSchema);
type Redeemer = Data.Static<
  typeof NativeScriptInvalidStep05SpendRedeemerSchema
>;
const Redeemer = asDataType<Redeemer>(
  NativeScriptInvalidStep05SpendRedeemerSchema,
);
const Step05EstimateCodec = asDataType<Redeemer>(
  NativeScriptInvalidStep05SpendRedeemerSchema,
);

/** Conservative pre-build redeemer cap leaving room for datum/tx overhead. */
export const MAX_STEP05_REDEEMER_BYTES = 12_500;
/** Release-envelope signed-tx cap below Cardano's 16,384 B maximum. */
const MAX_STEP05_TX_BYTES = 15_872;
const MAX_STEP05_TX_MEM = 13_200_000n;
const MAX_STEP05_TX_STEPS = 8_000_000_000n;

const samePeaks = (
  left: State["signer_peaks"],
  right: ReturnType<typeof nativeScriptInvalidSignerSet>["frontier"]["peaks"],
): boolean =>
  left.length === right.length &&
  left.every(
    (peak, index) =>
      peak.height === BigInt(right[index]!.height) &&
      peak.hash === Buffer.from(right[index]!.hash).toString("hex"),
  );

export const estimateStep05RedeemerBytes = (
  transition: ReturnType<typeof nativeScriptInvalidEvaluatePage>,
  placeholderIndex = 0n,
): number =>
  Data.to(
    {
      Continue: [
        transition.satisfied !== null
          ? {
              Finalize: {
                input_index: placeholderIndex,
                output_index: placeholderIndex,
                fraud_proof_mint_redeemer_index: placeholderIndex,
                ...transition.page,
              },
            }
          : {
              EvaluateStep: {
                input_index: placeholderIndex,
                output_index: placeholderIndex,
                ...transition.page,
              },
            },
      ],
    },
    Step05EstimateCodec,
  ).length / 2;

/** Shrinks `nodeBudget` by halving until the step-05 redeemer fits `maxRedeemerBytes`. */
export const selectNativeScriptInvalidStep05Page = ({
  context,
  position,
  nodeBudget = NATIVE_SCRIPT_INVALID_NODE_BATCH,
  maxRedeemerBytes = MAX_STEP05_REDEEMER_BYTES,
}: {
  readonly context: Parameters<typeof nativeScriptInvalidEvaluatePage>[0];
  readonly position: Parameters<typeof nativeScriptInvalidEvaluatePage>[1];
  readonly nodeBudget?: number;
  readonly maxRedeemerBytes?: number;
}) => {
  if (!Number.isSafeInteger(nodeBudget) || nodeBudget <= 0) {
    throw new Error(
      "native-script-invalid step 05: nodeBudget must be a positive integer",
    );
  }
  let currentBudget = nodeBudget;
  for (;;) {
    const transition = nativeScriptInvalidEvaluatePage(
      context,
      position,
      currentBudget,
    );
    const redeemerBytes = estimateStep05RedeemerBytes(transition);
    if (currentBudget === 1 || redeemerBytes <= maxRedeemerBytes) {
      return { budget: currentBudget, transition, redeemerBytes } as const;
    }
    currentBudget = Math.max(1, Math.floor(currentBudget / 2));
  }
};

const step05TxWithinBudget = (
  lucid: LucidEvolution,
  txCbor: string,
): boolean => {
  const protocol = lucid.config().protocolParameters;
  const maxBytes =
    protocol === undefined
      ? MAX_STEP05_TX_BYTES
      : Math.min(protocol.maxTxSize, MAX_STEP05_TX_BYTES);
  if (txCbor.length / 2 > maxBytes) return false;
  const used = transactionExUnits(txCbor);
  const maxMem =
    protocol === undefined
      ? MAX_STEP05_TX_MEM
      : BigInt(protocol.maxTxExMem) < MAX_STEP05_TX_MEM
        ? BigInt(protocol.maxTxExMem)
        : MAX_STEP05_TX_MEM;
  const maxSteps =
    protocol === undefined
      ? MAX_STEP05_TX_STEPS
      : BigInt(protocol.maxTxExSteps) < MAX_STEP05_TX_STEPS
        ? BigInt(protocol.maxTxExSteps)
        : MAX_STEP05_TX_STEPS;
  return used.mem <= maxMem && used.steps <= maxSteps;
};

const isStep05BudgetOrSizeError = (error: unknown): boolean => {
  const message = error instanceof Error ? error.message : String(error);
  return /size|budget|ex.?units|memory|steps|cpu|oversized|too large|16384|max.?tx/iu.test(
    message,
  );
};

export const buildNativeScriptInvalidStep05 = async ({
  lucid,
  contracts,
  categoryId,
  signer,
  threadOutRef,
  scriptIndex,
  scriptItemCbor,
  addressWitnessItems,
  unsafeSkipLocalViolationCheckForTest = false,
  nodeBudget = NATIVE_SCRIPT_INVALID_NODE_BATCH,
  referenceScriptUtxo,
  witnessReferenceScripts,
}: {
  readonly lucid: LucidEvolution;
  readonly contracts: NativeScriptInvalidContracts;
  readonly categoryId: string;
  readonly signer: ResolvedProverSigner;
  readonly threadOutRef: string;
  readonly scriptIndex: bigint;
  readonly scriptItemCbor: Uint8Array;
  readonly addressWitnessItems: readonly Uint8Array[];
  readonly unsafeSkipLocalViolationCheckForTest?: boolean;
  readonly nodeBudget?: number;
  readonly referenceScriptUtxo: UTxO;
  readonly witnessReferenceScripts?: FaultProofWitnessReferenceScripts;
}) => {
  const stepIndex = 4;
  const label = linearFaultStepLabel(FAMILY, stepIndex);
  if (!Number.isSafeInteger(nodeBudget) || nodeBudget <= 0) {
    throw new Error(`${label}: nodeBudget must be a positive integer`);
  }
  const { threadUtxo, threadToken } = await requireLinearFaultThreadUtxo({
    lucid,
    contracts,
    categoryId,
    family: FAMILY,
    stepIndex,
    threadOutRef,
  });
  const state = requireLinearFaultStepState<State>({
    threadUtxo,
    signer,
    schema: Datum,
    family: FAMILY,
    stepIndex,
  });
  const item = buildMidgardBoundedItem({
    fieldIndex: 6,
    itemIndex: Number(scriptIndex),
    bytes: scriptItemCbor,
  });
  if (item.commitment.toString("hex") !== state.item_commitment) {
    throw new Error(
      `${label}: script item does not match the thread commitment`,
    );
  }
  const script = decodeMidgardVersionedScript(scriptItemCbor);
  if (script.language !== "NativeCardano") {
    throw new Error(`${label}: selected witness is not a native script`);
  }
  const signerSet = nativeScriptInvalidSignerSet(
    addressWitnessItems,
    state.subject.direction === 1n ? state.bad_tx_id : undefined,
  );
  if (
    BigInt(signerSet.frontier.count) !== state.signer_count ||
    !samePeaks(state.signer_peaks, signerSet.frontier.peaks)
  ) {
    throw new Error(
      `${label}: signer preimage does not match the committed frontier`,
    );
  }
  const context = {
    item,
    signerSet,
    validityIntervalStart: state.validity_interval_start,
    validityIntervalEnd: state.validity_interval_end,
  };
  const position = nativeScriptInvalidEvaluatePositionOf(context, state);

  const buildAtBudget = async (
    transition: ReturnType<typeof nativeScriptInvalidEvaluatePage>,
  ) => {
    if (transition.satisfied !== null) {
      const result = await buildLinearFaultFinalize({
        lucid,
        family: FAMILY,
        stepIndex,
        step: contracts.steps[stepIndex],
        computationThread: contracts.computationThread,
        fraudProof: contracts.fraudProof,
        signer,
        threadUtxo,
        threadToken,
        spendRedeemerSchema: Redeemer,
        buildFamilyArgs: (layout) => ({
          Finalize: {
            input_index: layout.inputIndex,
            output_index: layout.outputIndex,
            fraud_proof_mint_redeemer_index: layout.fraudProofMintRedeemerIndex,
            ...transition.page,
          },
        }),
        referenceScriptUtxo,
        witnessReferenceScripts,
      });
      return {
        ...result,
        action: "Finalize" as const,
        position: transition.next,
      } as const;
    }

    signer.selectWallet(lucid);
    const stepReference = requireLinearFaultReferenceScript({
      utxo: referenceScriptUtxo,
      expectedScriptHash: contracts.steps[stepIndex].spendingScriptHash,
      family: FAMILY,
      stepIndex,
    });
    const nextDatum = Data.to(
      {
        fraud_prover: signer.paymentKeyHash,
        data: {
          ...state,
          ...nativeEvaluationStateFields(transition.next),
        },
      },
      Datum,
    );
    const outputMatches = computationThreadOutputPredicate({
      address: contracts.steps[stepIndex].spendingScriptAddress,
      datum: nextDatum,
      unit: threadToken.unit,
    });
    let outputIndex: bigint | undefined;
    const spendRedeemer = ((ctx) => {
      requireOwnSpendPurpose(ctx, threadUtxo, label);
      const inputIndex = requireInputIndex(ctx, threadUtxo, label);
      outputIndex = requireUniqueOutputIndex(ctx.outputs, outputMatches, label);
      return Data.to(
        {
          Continue: [
            {
              EvaluateStep: {
                input_index: inputIndex,
                output_index: outputIndex,
                ...transition.page,
              },
            },
          ],
        },
        Redeemer,
      );
    }) satisfies BuildTxWithRedeemer;
    const transaction = await buildLinearFaultContinue({
      lucid,
      signer,
      threadUtxo,
      threadUnit: threadToken.unit,
      stepReference,
      stepScript: contracts.steps[stepIndex].spendingScript,
      stepRole: label,
      nextAddress: contracts.steps[stepIndex].spendingScriptAddress,
      nextDatum,
      redeemer: spendRedeemer,
    });
    if (outputIndex === undefined)
      throw new Error(`${label}: unresolved layout`);
    return {
      transaction,
      action: "EvaluateStep" as const,
      nextThreadOutRef: `${transaction.txHash}#${outputIndex.toString()}`,
      position: transition.next,
    } as const;
  };

  let currentBudget = nodeBudget;
  for (;;) {
    const selected = selectNativeScriptInvalidStep05Page({
      context,
      position,
      nodeBudget: currentBudget,
    });
    currentBudget = selected.budget;
    const { transition } = selected;
    if (
      !unsafeSkipLocalViolationCheckForTest &&
      transition.satisfied !== null &&
      transition.satisfied !== (state.subject.direction === 1n)
    ) {
      throw new Error(`${label}: native script does not evaluate to false`);
    }
    try {
      const built = await buildAtBudget(transition);
      if (
        currentBudget > 1 &&
        !step05TxWithinBudget(lucid, built.transaction.signed.toCBOR())
      ) {
        lucid.clearUTxOOverride();
        currentBudget = Math.max(1, Math.floor(currentBudget / 2));
        continue;
      }
      return built;
    } catch (error) {
      if (currentBudget > 1 && isStep05BudgetOrSizeError(error)) {
        lucid.clearUTxOOverride();
        currentBudget = Math.max(1, Math.floor(currentBudget / 2));
        continue;
      }
      throw error;
    }
  }
};
