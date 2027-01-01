/** The validation-trace adapter's preparation of its artifact. One prepared
 * from inputs of the same content (the evidence, the replay context and the
 * classification), while the block's material stands, is returned again
 * rather than rebuilt by a fresh re-execution of the whole trace; other
 * inputs prepare it anew. */
import { requireReplayPredecessorLedger } from "../workflow/complete-replay.replay-context-identity.js";
import type { WorkflowJsonObject } from "../workflow/identity.js";
import type { FraudProofFamilyWorkflowAdapter } from "../workflow/orchestrator.fraud-proof-family-workflow-adapter.js";
import type { ValidationTraceClaimMaterial } from "./claim-material.js";
import { validationInputsDigest } from "./validation-inputs-digest.js";

type ArtifactInputs = Parameters<FraudProofFamilyWorkflowAdapter["prepare"]>[0];

/** The digest of `inputs`' content; undefined for inputs that are not plain
 * data. */
const digestOf = (inputs: object): string | undefined => {
  try {
    return validationInputsDigest(inputs);
  } catch {
    return undefined;
  }
};

export const validationTraceArtifactCheck = ({
  materials,
}: {
  /** Each block's claim material, as last prepared. */
  readonly materials: Map<string, ValidationTraceClaimMaterial>;
}) => {
  /** Each block's last preparation, by the digest of its inputs. */
  const preparedBy = new Map<
    string,
    Readonly<{ inputs: string; artifact: WorkflowJsonObject }>
  >();
  return {
    /** The block's artifact from `inputs`: the one last prepared from
     * inputs of the same content while its material stands, else `build`'s. */
    prepare: async (
      { evidence, replayContext, classification }: ArtifactInputs,
      build: () => Promise<WorkflowJsonObject>,
    ): Promise<WorkflowJsonObject> => {
      const { headerHash } = evidence;
      const inputs = digestOf({ evidence, replayContext, classification });
      const last = preparedBy.get(headerHash);
      if (
        inputs !== undefined &&
        last?.inputs === inputs &&
        materials.has(headerHash)
      ) {
        // The predecessor authority is admitted by identity, not by content.
        requireReplayPredecessorLedger({ evidence, context: replayContext });
        return last.artifact;
      }
      preparedBy.delete(headerHash);
      const artifact = await build();
      if (inputs !== undefined)
        preparedBy.set(headerHash, Object.freeze({ inputs, artifact }));
      return artifact;
    },
  };
};
