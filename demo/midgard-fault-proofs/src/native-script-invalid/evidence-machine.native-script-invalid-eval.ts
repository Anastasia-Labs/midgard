/** Off-chain twin of `native_script_invalid/step_05` (`NativeScriptEval.hs` +
 * `NativeScriptInvalid.hs:psignerHoldsStep05`): delegates the paged pre-order
 * token walk to `execution-native-script-invalid/evaluate.ts` with the
 * `SignerSetProof` frontier resolver. */
import type { MidgardBoundedItem } from "@al-ft/midgard-core";
import type * as SDK from "@al-ft/midgard-sdk/core";
import type * as SDKDa from "@al-ft/midgard-sdk/da";

import {
  findNativeEvaluationPosition,
  INITIAL_NATIVE_EVALUATION_POSITION,
  type NativeEvaluationPosition,
  nativeEvaluationStateFields,
  runNativeEvaluationPage,
} from "../execution-native-script-invalid/evaluate.js";
import type { NativeScriptInvalidSignerSet } from "./evidence-machine.native-script-invalid-signer-set.js";

export type NativeScriptInvalidEvalContext = {
  readonly item: MidgardBoundedItem;
  readonly signerSet: NativeScriptInvalidSignerSet;
  readonly validityIntervalStart: bigint;
  readonly validityIntervalEnd: bigint;
};

export type NativeScriptInvalidEvalPage = {
  readonly chunks: SDK.BoundedItemChunkProof[];
  readonly frames: SDKDa.NativeScriptFrame[];
  readonly signers: SDKDa.SignerSetProof[];
  readonly budget: bigint;
};

const ERROR_PREFIX = "native-script-invalid evaluation";

/** One evaluation page from `position` of at most `budget` reads and pops. */
export const nativeScriptInvalidEvaluatePage = (
  context: NativeScriptInvalidEvalContext,
  position: NativeEvaluationPosition,
  budget: number,
): {
  readonly page: NativeScriptInvalidEvalPage;
  readonly next: NativeEvaluationPosition;
  readonly satisfied: boolean | null;
} =>
  runNativeEvaluationPage(
    {
      item: context.item,
      validityIntervalStart: context.validityIntervalStart,
      validityIntervalEnd: context.validityIntervalEnd,
      resolveSigner: (keyHash) => {
        const query = context.signerSet.proofFor(keyHash);
        return {
          query,
          present:
            typeof query === "object" && "SignerMembershipProof" in query,
        };
      },
    },
    position,
    budget,
    ERROR_PREFIX,
  );

/** Reconstruct the unique walk position matching an on-chain step-05 datum. */
export const nativeScriptInvalidEvaluatePositionOf = (
  context: NativeScriptInvalidEvalContext,
  state: Readonly<{
    total_length: bigint;
    cursor: bigint;
    stack_root: string;
    stack_depth: bigint;
    pending: boolean | null;
  }>,
): NativeEvaluationPosition =>
  findNativeEvaluationPosition(
    (position) => nativeScriptInvalidEvaluatePage(context, position, 1).next,
    state,
    ERROR_PREFIX,
  );

export { INITIAL_NATIVE_EVALUATION_POSITION, nativeEvaluationStateFields };
