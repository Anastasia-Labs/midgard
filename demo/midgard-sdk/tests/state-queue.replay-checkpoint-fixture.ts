import { Data } from "@lucid-evolution/lucid";

import {
  deriveStateQueueAuthenticatedReplayCheckpoint,
  StateQueueRedeemer,
  type StateQueueRedeemer as StateQueueRedeemerType,
  type StateQueueTransitionDelta,
} from "../src/index.js";

export const h28 = (byte: string): string => byte.repeat(56);
export const h32 = (byte: string): string => byte.repeat(64);
export const outRef = (byte: string, index = 0): string =>
  `${h32(byte)}#${index.toString()}`;
export const hubOraclePolicyId = h28("a");
export const policy = h28("b");
export const header1 = h28("1");
export const header2 = h28("2");

export const redeemer = (value: StateQueueRedeemerType) => [
  {
    purpose: "mint",
    index: "0",
    cborHex: Data.to(value, StateQueueRedeemer),
  },
];
export const deriveRaw = ({
  sequence,
  queueDelta,
  value,
  spentInputOutRefs,
  withPolicy = true,
}: {
  sequence: number;
  queueDelta: StateQueueTransitionDelta;
  value?: StateQueueRedeemerType;
  spentInputOutRefs: readonly string[];
  withPolicy?: boolean;
}) => {
  const transactionHash = h32(sequence.toString(16));
  const lockOutRef = outRef("f", sequence);
  const lock =
    value !== undefined &&
    typeof value === "object" &&
    value !== null &&
    "InitV1" in value
      ? ({
          kind: "genesis",
          producedOutRef: `${transactionHash}#9`,
          nextDatum: "Idle",
        } as const)
      : value === "Deinit"
        ? ({
            kind: "deinit",
            consumedOutRef: lockOutRef,
            previousDatum: "Idle",
          } as const)
        : value !== undefined &&
            typeof value === "object" &&
            value !== null &&
            "CommitBlockHeader" in value
          ? ({
              kind: "idle_reference",
              referenceOutRef: lockOutRef,
              datum: "Idle",
            } as const)
          : value !== undefined &&
              typeof value === "object" &&
              value !== null &&
              "MergeToConfirmedStateV1" in value
            ? ({
                kind: "idle_reference",
                referenceOutRef: lockOutRef,
                datum: "Idle",
              } as const)
            : value !== undefined &&
                typeof value === "object" &&
                value !== null &&
                "RemoveUnavailableBlockAfterTimeout" in value
              ? (() => {
                  const timeout = value.RemoveUnavailableBlockAfterTimeout;
                  const identity = {
                    AvailabilityChallenge: {
                      challenge_asset_name: timeout.challenge_asset_name,
                    },
                  } as const;
                  return {
                    kind: "correction_transition",
                    consumedOutRef: lockOutRef,
                    continuedOutRef: `${transactionHash}#9`,
                    targetHeaderHash: timeout.unavailable_header_hash,
                    correctionIdentity: identity,
                    previousDatum: "Idle",
                    nextDatum:
                      "RemoveLastUnavailableBlock" in timeout.removal_approach
                        ? "Idle"
                        : {
                            Locked: {
                              target_header_hash:
                                timeout.unavailable_header_hash,
                              correction_identity: identity,
                            },
                          },
                  } as const;
                })()
              : value !== undefined &&
                  typeof value === "object" &&
                  value !== null &&
                  "RemoveFraudulentBlockHeader" in value
                ? (() => {
                    const target =
                      value.RemoveFraudulentBlockHeader
                        .fraudulent_blocks_header_hash;
                    const identity = {
                      FraudProof: {
                        fraud_proof_asset_name: `00000001${target}`,
                      },
                    } as const;
                    return {
                      kind: "correction_transition",
                      consumedOutRef: lockOutRef,
                      continuedOutRef: `${transactionHash}#9`,
                      targetHeaderHash: target,
                      correctionIdentity: identity,
                      previousDatum: "Idle",
                      nextDatum:
                        "RemoveLastFraudulentBlock" in
                        value.RemoveFraudulentBlockHeader.block_removal_approach
                          ? "Idle"
                          : {
                              Locked: {
                                target_header_hash: target,
                                correction_identity: identity,
                              },
                            },
                    } as const;
                  })()
                : ({ kind: "none" } as const);
  const referenceInputOutRefs =
    lock.kind === "idle_reference" ? [lock.referenceOutRef] : [];
  const exactSpentInputOutRefs =
    lock.kind === "correction_transition" || lock.kind === "deinit"
      ? [...spentInputOutRefs, lock.consumedOutRef]
      : spentInputOutRefs;
  return deriveStateQueueAuthenticatedReplayCheckpoint({
    hubOraclePolicyId,
    stateQueuePolicyId: policy,
    transactionHash,
    blockHash: h32((sequence + 4).toString(16)),
    slot: (100 + sequence).toString(),
    blockNo: (90 + sequence).toString(),
    transactionIndex: "0",
    chainPointId: h32((sequence + 8).toString(16)),
    finalityDepth: "30",
    mintPolicyIds: withPolicy ? [policy] : [],
    redeemers: value === undefined ? [] : redeemer(value),
    spentInputOutRefs: exactSpentInputOutRefs,
    referenceInputOutRefs,
    correctionLockWitness: lock,
    queueDelta,
  });
};

export const derive = (args: Parameters<typeof deriveRaw>[0]) => {
  const checkpoint = deriveRaw(args);
  if (checkpoint === null) throw new Error("invalid checkpoint fixture");
  return checkpoint;
};

export const mergeRedeemer = (indices = "01"): StateQueueRedeemerType => ({
  MergeToConfirmedStateV1: {
    yield_to_ref_input_index: 0n,
    header_input_indices: indices,
    confirmed_state_input_index: 0n,
    confirmed_state_output_index: 0n,
    mmr_append_witness: null,
    fee_credits: [],
  },
});

export const appendFixture = (
  children: readonly string[],
  indices?: readonly number[],
) => {
  const h1Ref = outRef("3");
  return deriveRaw({
    sequence: 2,
    queueDelta: {
      previousLength: 2,
      nextLength: 2 + children.length,
      consumedNodes: [
        { headerHash: header1, nextHeaderHash: null, outRef: h1Ref },
      ],
      producedNodes: [header1, ...children].map((headerHash, i, all) => ({
        headerHash,
        nextHeaderHash: all[i + 1] ?? null,
        outRef: outRef("2", indices?.[i] ?? i),
      })),
    },
    value: {
      CommitBlockHeader: {
        yield_to_ref_input_index: 0n,
        new_block_output_index: 1n,
        continued_latest_block_output_index: 0n,
        operator: h28("9"),
        scheduler_ref_input_index: 0n,
        active_operator_ref_input_index: 0n,
      },
    },
    spentInputOutRefs: [h1Ref],
  });
};
