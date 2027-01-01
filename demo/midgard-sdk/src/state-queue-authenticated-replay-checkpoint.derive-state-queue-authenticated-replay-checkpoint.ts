import {
  canonicalRedeemer,
  type DeriveStateQueueAuthenticatedReplayCheckpointInput,
  STATE_QUEUE_AUTHENTICATED_REPLAY_CHECKPOINT_SCHEMA_VERSION,
  type StateQueueAuthenticatedReplayCheckpoint,
  type StateQueueAuthenticatedReplayCheckpointKind,
} from "./state-queue-authenticated-replay-checkpoint.canonical-redeemer.js";
import {
  deriveStateQueueAuthenticatedTransition,
  parseStateQueueCorrectionLockWitness,
  parseStateQueueTransitionDelta,
  type StateQueueAuthenticatedTransition,
  type StateQueueTransitionRedeemer,
} from "./state-queue-correction-transition.js";
import {
  digest,
  HEX_28,
  HEX_32,
  type Json,
  NATURAL,
  OUT_REF,
} from "./state-queue-correction-transition.state-queue-correction-lock-witness.js";

const isTerminalStateQueueRedeemer = (value: unknown): boolean =>
  typeof value === "object" &&
  value !== null &&
  ("MergeToConfirmedStateV1" in value ||
    "RemoveFraudulentBlockHeader" in value ||
    "RemoveUnavailableBlockAfterTimeout" in value);

export const deriveStateQueueAuthenticatedReplayCheckpoint = (
  input: DeriveStateQueueAuthenticatedReplayCheckpointInput,
): StateQueueAuthenticatedReplayCheckpoint | null => {
  const delta = parseStateQueueTransitionDelta(input.queueDelta);
  const lock = parseStateQueueCorrectionLockWitness(
    input.correctionLockWitness,
  );
  if (
    !HEX_28.test(input.hubOraclePolicyId) ||
    !HEX_28.test(input.stateQueuePolicyId) ||
    !HEX_32.test(input.transactionHash) ||
    !HEX_32.test(input.blockHash) ||
    !HEX_32.test(input.chainPointId) ||
    !NATURAL.test(input.slot) ||
    !NATURAL.test(input.blockNo) ||
    !NATURAL.test(input.transactionIndex) ||
    !NATURAL.test(input.finalityDepth) ||
    BigInt(input.finalityDepth) === 0n ||
    delta === null ||
    lock === null ||
    input.mintPolicyIds.some((policy) => !HEX_28.test(policy)) ||
    new Set(input.mintPolicyIds).size !== input.mintPolicyIds.length ||
    input.mintPolicyIds.some(
      (policy, index) =>
        index > 0 && input.mintPolicyIds[index - 1]!.localeCompare(policy) >= 0,
    ) ||
    input.spentInputOutRefs.some((reference) => !OUT_REF.test(reference)) ||
    new Set(input.spentInputOutRefs).size !== input.spentInputOutRefs.length ||
    input.referenceInputOutRefs.some((reference) => !OUT_REF.test(reference)) ||
    new Set(input.referenceInputOutRefs).size !==
      input.referenceInputOutRefs.length
  ) {
    return null;
  }
  const decoded = canonicalRedeemer(input);
  let terminal: StateQueueAuthenticatedTransition | null = null;
  let checkpointKind: StateQueueAuthenticatedReplayCheckpointKind;
  let stateQueueMintRedeemer: StateQueueTransitionRedeemer | null = null;
  if (decoded !== null && isTerminalStateQueueRedeemer(decoded.decoded)) {
    terminal = deriveStateQueueAuthenticatedTransition(input);
    if (terminal === null) return null;
    checkpointKind = terminal.transitionKind;
    stateQueueMintRedeemer = terminal.stateQueueMintRedeemer;
  } else {
    const spent = new Set(input.spentInputOutRefs);
    if (!delta.consumedNodes.every(({ outRef }) => spent.has(outRef))) {
      return null;
    }
    if (decoded === null) {
      if (
        input.mintPolicyIds.includes(input.stateQueuePolicyId) ||
        delta.previousLength < 1 ||
        delta.nextLength !== delta.previousLength ||
        delta.consumedNodes.length !== 1 ||
        delta.producedNodes.length !== 1
      ) {
        return null;
      }
      const consumed = delta.consumedNodes[0]!;
      const produced = delta.producedNodes[0]!;
      if (
        produced.outRef === consumed.outRef ||
        produced.headerHash !== consumed.headerHash ||
        produced.nextHeaderHash !== consumed.nextHeaderHash ||
        !produced.outRef.startsWith(`${input.transactionHash}#`)
      ) {
        return null;
      }
      checkpointKind = "datum_update";
    } else {
      stateQueueMintRedeemer = decoded.redeemer;
      const value = decoded.decoded;
      if (typeof value === "object" && value !== null && "InitV1" in value) {
        if (
          delta.previousLength !== 0 ||
          delta.nextLength !== 1 ||
          delta.consumedNodes.length !== 0 ||
          delta.producedNodes.length !== 1 ||
          delta.producedNodes[0]!.headerHash !== null ||
          delta.producedNodes[0]!.nextHeaderHash !== null ||
          delta.producedNodes[0]!.outRef !==
            `${input.transactionHash}#${value.InitV1.output_index.toString()}`
        ) {
          return null;
        }
        checkpointKind = "init";
      } else if (value === "Deinit") {
        if (
          delta.previousLength !== 1 ||
          delta.nextLength !== 0 ||
          delta.consumedNodes.length !== 1 ||
          delta.producedNodes.length !== 0 ||
          delta.consumedNodes[0]!.headerHash !== null ||
          delta.consumedNodes[0]!.nextHeaderHash !== null
        ) {
          return null;
        }
        checkpointKind = "deinit";
      } else if (
        typeof value === "object" &&
        value !== null &&
        "CommitBlockHeader" in value
      ) {
        const commit = value.CommitBlockHeader;
        const [continued, ...children] = delta.producedNodes;
        const [priorTail] = delta.consumedNodes;
        // The delta parser checks distinct identities, links, the size bound
        // and length change. Bind that exact path to the mint's output indices.
        if (
          delta.previousLength < 1 ||
          delta.consumedNodes.length !== 1 ||
          priorTail!.nextHeaderHash !== null ||
          children.length === 0 ||
          continued!.headerHash !== priorTail!.headerHash ||
          continued!.outRef !==
            `${input.transactionHash}#${commit.continued_latest_block_output_index.toString()}` ||
          children.at(-1)!.nextHeaderHash !== null ||
          children.some(
            (child, index) =>
              child.outRef !==
              `${input.transactionHash}#${(commit.new_block_output_index + BigInt(index)).toString()}`,
          )
        ) {
          return null;
        }
        checkpointKind = "append";
      } else {
        return null;
      }
    }
  }
  const lockTopologyIsExact =
    checkpointKind === "init"
      ? lock.kind === "genesis" &&
        lock.nextDatum === "Idle" &&
        lock.producedOutRef.startsWith(`${input.transactionHash}#`)
      : checkpointKind === "deinit"
        ? lock.kind === "deinit" &&
          lock.previousDatum === "Idle" &&
          input.spentInputOutRefs.includes(lock.consumedOutRef)
        : checkpointKind === "append"
          ? lock.kind === "idle_reference" &&
            lock.datum === "Idle" &&
            input.referenceInputOutRefs.includes(lock.referenceOutRef) &&
            !input.spentInputOutRefs.includes(lock.referenceOutRef)
          : checkpointKind === "datum_update"
            ? lock.kind === "none"
            : terminal !== null;
  if (!lockTopologyIsExact) return null;
  const canonical = {
    schemaVersion: STATE_QUEUE_AUTHENTICATED_REPLAY_CHECKPOINT_SCHEMA_VERSION,
    hubOraclePolicyId: input.hubOraclePolicyId,
    stateQueuePolicyId: input.stateQueuePolicyId,
    transactionHash: input.transactionHash,
    blockHash: input.blockHash,
    slot: input.slot,
    blockNo: input.blockNo,
    transactionIndex: input.transactionIndex,
    chainPointId: input.chainPointId,
    finalityDepth: input.finalityDepth,
    checkpointKind,
    mintPolicyIds: input.mintPolicyIds,
    stateQueueMintRedeemer,
    spentInputOutRefs: input.spentInputOutRefs,
    referenceInputOutRefs: input.referenceInputOutRefs,
    correctionLockWitness: lock,
    queueDelta: delta,
    terminalTransition: terminal,
  } satisfies Omit<StateQueueAuthenticatedReplayCheckpoint, "checkpointDigest">;
  return Object.freeze({
    ...canonical,
    checkpointDigest: digest(canonical as unknown as Json),
  });
};
