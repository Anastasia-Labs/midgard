/** Build one counted opening using indices from the completed transaction.
 * The caller attaches the corresponding existing direct/published verifier. */
import * as SDK from "@al-ft/midgard-sdk/core";
import type { RedeemerContext } from "@lucid-evolution/lucid";

import type { PublishedProofChunk } from "../proof-chunk-carriage.js";

export const carriedCountedMembership = <K, V>({
  witness,
  ctx,
  publishedChunks = [],
  label,
}: {
  readonly witness: SDK.RootMembershipProof<K, V>;
  readonly ctx: RedeemerContext;
  readonly publishedChunks?: readonly PublishedProofChunk[];
  readonly label: string;
}) => {
  const carriage: SDK.MembershipCarriage =
    publishedChunks.length === 0
      ? {
          RedeemerCarriedMembership: {
            membership_proof: witness.proof,
          },
        }
      : {
          PublishedChunkMembership: [
            {
              ordered_chunk_reference_input_indices: publishedChunks.map(
                (chunk) =>
                  SDK.requireReferenceInputIndex(ctx, chunk.utxo, label),
              ),
            },
          ],
        };
  return {
    phas_root: witness.phas_root,
    key: witness.key,
    value: witness.value,
    carriage,
  };
};
