import type { FraudProofRawL1Transaction } from "@al-ft/midgard-fault-proofs/workflow/raw-l1-snapshot";
import type * as SDK from "@al-ft/midgard-sdk/core";
import type * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import { CML, coreToTxOutput } from "@lucid-evolution/lucid";

import {
  type LockOutput,
  type QueueOutput,
} from "./authenticated-state-queue-observation.parse-persisted-header.js";
import {
  lockOutput,
  queueOutput,
} from "./authenticated-state-queue-observation.queue-output.js";

const toDeltaNode = (output: QueueOutput): SDKStateQueue.StateQueueDeltaNode =>
  Object.freeze({
    headerHash: output.node.headerHash,
    outRef: output.node.outRef,
    nextHeaderHash: output.nextHeaderHash,
  });

/**
 * Verifies and computes an O(1) `StateQueueTransitionDelta` for a single L1
 * transaction without reading or cloning the rest of the queue.
 */
export const reconstructQueueDelta = async ({
  previousLength,
  transactionHash,
  spentInputOutRefs,
  resolvedInputs,
  outputs,
  stateQueueAddress,
  stateQueuePolicyId,
  lookupLiveOutRef,
  isHeaderLive,
}: {
  previousLength: number;
  transactionHash: string;
  spentInputOutRefs: readonly string[];
  resolvedInputs: FraudProofRawL1Transaction["resolvedInputs"];
  outputs: readonly QueueOutput[];
  stateQueueAddress: string;
  stateQueuePolicyId: string;
  lookupLiveOutRef: (
    outRef: string,
  ) => Promise<SDKStateQueue.StateQueueDeltaNode | null>;
  isHeaderLive: (headerHash: string) => Promise<boolean>;
}): Promise<SDKStateQueue.StateQueueTransitionDelta> => {
  const spent = new Set(spentInputOutRefs);
  const consumedDecoded = resolvedInputs.flatMap((input) => {
    const parsed = CML.TransactionOutput.from_cbor_hex(input.outputCbor);
    try {
      const decoded = queueOutput({
        output: parsed,
        outRef: input.outRef,
        stateQueueAddress,
        stateQueuePolicyId,
      });
      return decoded === null ? [] : [decoded];
    } finally {
      parsed.free();
    }
  });

  // Init from an empty queue: 0 consumed, 1 produced root linking to null.
  if (previousLength === 0) {
    if (
      consumedDecoded.length !== 0 ||
      outputs.length !== 1 ||
      outputs[0]!.node.headerHash !== null ||
      outputs[0]!.nextHeaderHash !== null ||
      !outputs[0]!.node.outRef.startsWith(`${transactionHash}#`)
    ) {
      throw new Error(
        "state-queue inputs do not extend the authenticated queue cursor",
      );
    }
    return Object.freeze({
      previousLength: 0,
      nextLength: 1,
      consumedNodes: Object.freeze([]),
      producedNodes: Object.freeze([toDeltaNode(outputs[0]!)]),
    });
  }

  if (consumedDecoded.length === 0 || consumedDecoded.length > 2) {
    throw new Error(
      "state-queue inputs do not extend the authenticated queue cursor",
    );
  }
  const consumedLive: SDKStateQueue.StateQueueDeltaNode[] = [];
  for (const item of consumedDecoded) {
    if (!spent.has(item.node.outRef)) {
      throw new Error(
        "state-queue inputs do not extend the authenticated queue cursor",
      );
    }
    const live = await lookupLiveOutRef(item.node.outRef);
    if (
      live === null ||
      live.headerHash !== item.node.headerHash ||
      live.nextHeaderHash !== item.nextHeaderHash
    ) {
      throw new Error(
        "state-queue inputs do not extend the authenticated queue cursor",
      );
    }
    consumedLive.push(live);
  }

  // Deinit: 1 consumed root (linking to null), 0 produced outputs.
  if (outputs.length === 0) {
    if (
      previousLength !== 1 ||
      consumedLive.length !== 1 ||
      consumedLive[0]!.headerHash !== null ||
      consumedLive[0]!.nextHeaderHash !== null
    ) {
      throw new Error("state-queue transaction removed or misplaced the root");
    }
    return Object.freeze({
      previousLength: 1,
      nextLength: 0,
      consumedNodes: Object.freeze([consumedLive[0]!]),
      producedNodes: Object.freeze([]),
    });
  }

  if (
    outputs.some(({ node }) => !node.outRef.startsWith(`${transactionHash}#`))
  ) {
    throw new Error("state-queue output links or continuation are invalid");
  }

  // In-place datum update: 1 consumed, 1 produced with identical headerHash & link.
  if (consumedLive.length === 1 && outputs.length === 1) {
    const c = consumedLive[0]!;
    const p = toDeltaNode(outputs[0]!);
    if (p.headerHash !== c.headerHash) {
      throw new Error(
        "state-queue continuation was not backed by its exact input",
      );
    }
    if (p.nextHeaderHash !== c.nextHeaderHash) {
      throw new Error("state-queue output links or continuation are invalid");
    }
    return Object.freeze({
      previousLength,
      nextLength: previousLength,
      consumedNodes: Object.freeze([c]),
      producedNodes: Object.freeze([p]),
    });
  }

  // Append at tail: 1 consumed tail, 2 produced [continuedTail, newTail].
  if (consumedLive.length === 1 && outputs.length === 2) {
    const tail = consumedLive[0]!;
    if (tail.nextHeaderHash !== null) {
      throw new Error("state-queue output links or continuation are invalid");
    }
    const [a, b] = [toDeltaNode(outputs[0]!), toDeltaNode(outputs[1]!)];
    const ordered:
      | readonly [
          SDKStateQueue.StateQueueDeltaNode,
          SDKStateQueue.StateQueueDeltaNode,
        ]
      | null =
      a.headerHash === tail.headerHash && b.headerHash !== null
        ? [a, b]
        : b.headerHash === tail.headerHash && a.headerHash !== null
          ? [b, a]
          : null;
    if (ordered === null) {
      throw new Error(
        "state-queue transaction introduced a non-canonical identity set",
      );
    }
    const [continuedTail, newTail] = ordered;
    if (
      newTail.headerHash === null ||
      newTail.headerHash === tail.headerHash ||
      (await isHeaderLive(newTail.headerHash))
    ) {
      throw new Error(
        "state-queue continuation was not backed by its exact input",
      );
    }
    if (
      continuedTail.nextHeaderHash !== newTail.headerHash ||
      newTail.nextHeaderHash !== null
    ) {
      throw new Error("state-queue output links or continuation are invalid");
    }
    return Object.freeze({
      previousLength,
      nextLength: previousLength + 1,
      consumedNodes: Object.freeze([tail]),
      producedNodes: Object.freeze([continuedTail, newTail]),
    });
  }

  // Merge or single-node removal: 2 consumed [anchor, removed], 1 produced [continuedAnchor].
  if (consumedLive.length === 2 && outputs.length === 1) {
    const [a, b] = consumedLive;
    const ordered:
      | readonly [
          SDKStateQueue.StateQueueDeltaNode,
          SDKStateQueue.StateQueueDeltaNode,
        ]
      | null =
      b!.headerHash !== null && a!.nextHeaderHash === b!.headerHash
        ? [a!, b!]
        : a!.headerHash !== null && b!.nextHeaderHash === a!.headerHash
          ? [b!, a!]
          : null;
    if (ordered === null) {
      throw new Error("state-queue output links or continuation are invalid");
    }
    const [anchor, removed] = ordered;
    const continuedAnchor = toDeltaNode(outputs[0]!);
    if (continuedAnchor.headerHash !== anchor.headerHash) {
      if (anchor.headerHash === null) {
        throw new Error(
          "state-queue transaction removed or misplaced the root",
        );
      }
      throw new Error(
        "state-queue continuation was not backed by its exact input",
      );
    }
    if (continuedAnchor.nextHeaderHash !== removed.nextHeaderHash) {
      throw new Error("state-queue output links or continuation are invalid");
    }
    return Object.freeze({
      previousLength,
      nextLength: previousLength - 1,
      consumedNodes: Object.freeze([anchor, removed]),
      producedNodes: Object.freeze([continuedAnchor]),
    });
  }

  throw new Error("state-queue output links or continuation are invalid");
};

export const decodeLockOutputs = ({
  body,
  transactionHash,
  correctionLockAddress,
  hubOraclePolicyId,
}: {
  body: CML.TransactionBody;
  transactionHash: string;
  correctionLockAddress: string;
  hubOraclePolicyId: string;
}): readonly LockOutput[] => {
  const result: LockOutput[] = [];
  const outputs = body.outputs();
  for (let index = 0; index < outputs.len(); index += 1) {
    const decoded = lockOutput({
      output: outputs.get(index),
      outRef: `${transactionHash}#${index.toString()}`,
      correctionLockAddress,
      hubOraclePolicyId,
    });
    if (decoded !== null) result.push(decoded);
  }
  return result;
};

export const orderedResolved = (
  labels: readonly string[],
  values: FraudProofRawL1Transaction["resolvedInputs"],
): readonly FraudProofRawL1Transaction["resolvedInputs"][number][] => {
  const byRef = new Map(values.map((value) => [value.outRef, value]));
  return labels.map((label) => {
    const value = byRef.get(label);
    if (value === undefined)
      throw new Error("resolved input order is incomplete");
    return value;
  });
};

/**
 * The values of `labels` that resolved, in label order. For a reader whose
 * unresolved inputs are known to carry no protocol unit (the follower's
 * tracked set covers every queue, lock and fraud-proof output), so a missing
 * label is a plain input rather than an incomplete read.
 */
export const resolvedInOrder = (
  labels: readonly string[],
  values: FraudProofRawL1Transaction["resolvedInputs"],
): readonly FraudProofRawL1Transaction["resolvedInputs"][number][] => {
  const byRef = new Map(values.map((value) => [value.outRef, value]));
  return labels.flatMap((label) => {
    const value = byRef.get(label);
    return value === undefined ? [] : [value];
  });
};

export const fraudProofIdentity = ({
  proof,
  fraudProofPolicyId,
  fraudProofAddress,
  targetHeaderHash,
}: {
  proof: FraudProofRawL1Transaction["resolvedReferenceInputs"][number];
  fraudProofPolicyId: string;
  fraudProofAddress: string;
  targetHeaderHash: string;
}): SDK.CorrectionIdentity => {
  const output = CML.TransactionOutput.from_cbor_hex(proof.outputCbor);
  try {
    const core = coreToTxOutput(output);
    const matching = Object.entries(core.assets).filter(([unit, quantity]) => {
      const assetName = unit.slice(fraudProofPolicyId.length);
      return (
        unit.startsWith(fraudProofPolicyId) &&
        quantity === 1n &&
        /^[0-9a-f]{64}$/u.test(assetName) &&
        assetName.slice(8) === targetHeaderHash
      );
    });
    if (
      core.address !== fraudProofAddress ||
      matching.length !== 1 ||
      Object.entries(core.assets).filter(
        ([unit, quantity]) =>
          unit.startsWith(fraudProofPolicyId) && quantity !== 0n,
      ).length !== 1 ||
      output.datum()?.as_datum() === undefined
    ) {
      throw new Error(
        "fraud correction reference is not the exact permanent proof",
      );
    }
    return {
      FraudProof: {
        fraud_proof_asset_name: matching[0]![0].slice(
          fraudProofPolicyId.length,
        ),
      },
    };
  } finally {
    output.free();
  }
};
