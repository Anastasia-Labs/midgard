import * as SDK from "@al-ft/midgard-sdk/core";
import { Data, toUnit, type UTxO } from "@lucid-evolution/lucid";

import type { JourneyBlock } from "./fixture.js";

/** State queue outputs of `policyId` at `address`, as the staging reads them. */
export const stateQueueOutputs = ({
  policyId,
  address,
  commitTxHash,
}: {
  policyId: string;
  address: string;
  /** The transaction an output carries unless one is named. */
  commitTxHash: string;
}) => {
  const unit = (headerHash: string) =>
    toUnit(policyId, SDK.STATE_QUEUE_NODE_ASSET_NAME_PREFIX + headerHash);
  /** The queue's tail node holding `block`, with its DA commitment. */
  const queueOutput = (
    block: JourneyBlock,
    daCommitment: SDK.StateQueueNode["da_commitment"] = "cd".repeat(32),
    txHash = commitTxHash,
    availabilityChallenge: SDK.StateQueueNode["availability_challenge"] = null,
  ): UTxO => ({
    txHash,
    outputIndex: 0,
    address,
    assets: { lovelace: 5_000_000n, [unit(block.headerHash)]: 1n },
    datum: SDK.encodeLinkedListNodeView({
      key: { Key: { key: block.headerHash } },
      next: "Empty",
      data: Data.castTo(
        {
          proven_fraud: null,
          header: block.header,
          block_time: block.header.endTime,
          da_commitment: daCommitment,
          availability_challenge: availabilityChallenge,
        },
        SDK.StateQueueNode,
      ),
    }),
  });
  return { unit, queueOutput };
};
