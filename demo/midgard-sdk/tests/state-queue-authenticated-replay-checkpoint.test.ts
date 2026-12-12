import { Data } from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import {
  deriveStateQueueAuthenticatedReplayCheckpoint,
  parseStateQueueAuthenticatedReplayCheckpoint,
  StateQueueRedeemer,
  type StateQueueRedeemer as StateQueueRedeemerType,
  type StateQueueTransitionDelta,
} from "../src/index.js";

const h28 = (byte: string): string => byte.repeat(56);
const h32 = (byte: string): string => byte.repeat(64);
const outRef = (byte: string, index = 0): string =>
  `${h32(byte)}#${index.toString()}`;
const hubOraclePolicyId = h28("a");
const policy = h28("b");
const header1 = h28("1");
const header2 = h28("2");

const redeemer = (value: StateQueueRedeemerType) => [
  {
    purpose: "mint",
    index: "0",
    cborHex: Data.to(value, StateQueueRedeemer),
  },
];
const deriveRaw = ({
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

const derive = (args: Parameters<typeof deriveRaw>[0]) => {
  const checkpoint = deriveRaw(args);
  if (checkpoint === null) throw new Error("invalid checkpoint fixture");
  return checkpoint;
};

const mergeRedeemer = (root: string): StateQueueRedeemerType => ({
  MergeToConfirmedStateV1: {
    yield_to_ref_input_index: 0n,
    header_node_key: header1,
    confirmed_state_input_outref: {
      transactionId: root.slice(0, 64),
      outputIndex: BigInt(root.split("#")[1]!),
    },
    confirmed_state_output_index: 0n,
    mmr_append_witness: null,
    fee_credit: null,
  },
});

const appendFixture = (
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

describe("authenticated state-queue replay checkpoint V1", () => {
  it("embeds exact timeout and fraud-removal terminal envelopes using O(1) queueDelta", () => {
    const h1Ref = outRef("1");
    const h2Ref = outRef("2");
    const timeout = derive({
      sequence: 6,
      queueDelta: {
        previousLength: 3,
        nextLength: 2,
        consumedNodes: [
          { headerHash: header1, nextHeaderHash: header2, outRef: h1Ref },
          { headerHash: header2, nextHeaderHash: null, outRef: h2Ref },
        ],
        producedNodes: [
          {
            headerHash: header1,
            nextHeaderHash: null,
            outRef: `${h32("6")}#0`,
          },
        ],
      },
      value: {
        RemoveUnavailableBlockAfterTimeout: {
          yield_to_ref_input_index: 0n,
          unavailable_header_hash: header1,
          challenge_asset_name: `44414348${header1}`,
          removal_approach: {
            PruneUnavailableBlockDescendant: {
              unavailable_node_input_outref: {
                transactionId: h32("1"),
                outputIndex: 0n,
              },
              unavailable_node_output_index: 0n,
            },
          },
        },
      },
      spentInputOutRefs: [h1Ref, h2Ref],
    });
    const fraud = derive({
      sequence: 7,
      queueDelta: {
        previousLength: 3,
        nextLength: 2,
        consumedNodes: [
          { headerHash: header1, nextHeaderHash: header2, outRef: h1Ref },
          { headerHash: header2, nextHeaderHash: null, outRef: h2Ref },
        ],
        producedNodes: [
          {
            headerHash: header1,
            nextHeaderHash: null,
            outRef: `${h32("7")}#0`,
          },
        ],
      },
      value: {
        RemoveFraudulentBlockHeader: {
          yield_to_ref_input_index: 0n,
          fraudulent_operator: h28("f"),
          fraudulent_blocks_header_hash: header2,
          slashing_approach: {
            OperatorAlreadySlashed: {
              active_operators_element_ref_input_index: 0n,
              retired_operators_element_ref_input_index: 1n,
            },
          },
          fraud_proof_ref_input_index: 0n,
          block_removal_approach: {
            RemoveLastFraudulentBlock: {
              anchor_element_input_outref: {
                transactionId: h32("1"),
                outputIndex: 0n,
              },
              anchor_element_output_index: 0n,
            },
          },
        },
      },
      spentInputOutRefs: [h1Ref, h2Ref],
    });
    expect([timeout.checkpointKind, fraud.checkpointKind]).toEqual([
      "timeout_correction",
      "fraud_removal",
    ]);
    expect(timeout.terminalTransition?.correctionTransition).not.toBeNull();
    expect(fraud.terminalTransition?.correctionTransition).toBeNull();
    expect(fraud.terminalTransition?.removedHeaderHashes).toEqual([header2]);
    expect(parseStateQueueAuthenticatedReplayCheckpoint(fraud)).toEqual(fraud);
  });

  it("binds up to four distinct and consecutive child outputs to the mint", () => {
    const children = [header2, h28("4"), h28("3"), h28("5")];
    for (let n = 2; n <= 4; n++) {
      const checkpoint = appendFixture(children.slice(0, n));
      expect(checkpoint?.checkpointKind).toBe("append");
      expect(parseStateQueueAuthenticatedReplayCheckpoint(checkpoint)).toEqual(
        checkpoint,
      );
    }
    expect(appendFixture([])).toBeNull();
    expect(appendFixture([...children, h28("6")])).toBeNull();
    expect(appendFixture([header2, h28("3"), header2])).toBeNull();
    expect(appendFixture(children, [0, 1, 3, 2, 4])).toBeNull();
    expect(appendFixture(children, [0, 1, 2, 3, 5])).toBeNull();
    expect(appendFixture(children, [0, 1, 2, 3, 0])).toBeNull();
  });

  it("derives init, append, no-mint datum update, merge, and deinit", () => {
    const init = derive({
      sequence: 1,
      queueDelta: {
        previousLength: 0,
        nextLength: 1,
        consumedNodes: [],
        producedNodes: [
          { headerHash: null, nextHeaderHash: null, outRef: `${h32("1")}#0` },
        ],
      },
      value: { InitV1: { output_index: 0n } },
      spentInputOutRefs: [],
    });
    const rootRef = init.queueDelta.producedNodes[0]!.outRef;
    const append = appendFixture([header2])!;
    const appendedH1Ref = append.queueDelta.producedNodes[0]!.outRef;
    const update = derive({
      sequence: 3,
      queueDelta: {
        previousLength: 3,
        nextLength: 3,
        consumedNodes: [
          {
            headerHash: header1,
            nextHeaderHash: header2,
            outRef: appendedH1Ref,
          },
        ],
        producedNodes: [
          {
            headerHash: header1,
            nextHeaderHash: header2,
            outRef: `${h32("3")}#0`,
          },
        ],
      },
      spentInputOutRefs: [appendedH1Ref],
      withPolicy: false,
    });
    const updatedH1Ref = update.queueDelta.producedNodes[0]!.outRef;
    const merge = derive({
      sequence: 4,
      queueDelta: {
        previousLength: 3,
        nextLength: 2,
        consumedNodes: [
          { headerHash: null, nextHeaderHash: header1, outRef: rootRef },
          {
            headerHash: header1,
            nextHeaderHash: header2,
            outRef: updatedH1Ref,
          },
        ],
        producedNodes: [
          {
            headerHash: null,
            nextHeaderHash: header2,
            outRef: `${h32("4")}#0`,
          },
        ],
      },
      value: mergeRedeemer(rootRef),
      spentInputOutRefs: [rootRef, updatedH1Ref],
    });
    const mergedRootRef = merge.queueDelta.producedNodes[0]!.outRef;
    const deinit = derive({
      sequence: 5,
      queueDelta: {
        previousLength: 1,
        nextLength: 0,
        consumedNodes: [
          { headerHash: null, nextHeaderHash: null, outRef: mergedRootRef },
        ],
        producedNodes: [],
      },
      value: "Deinit",
      spentInputOutRefs: [mergedRootRef],
    });
    expect(
      [init, append, update, merge, deinit].map((item) => item.checkpointKind),
    ).toEqual(["init", "append", "datum_update", "merge", "deinit"]);
    expect(merge.terminalTransition?.transitionKind).toBe("merge");
    for (const item of [init, append, update, merge, deinit]) {
      expect(parseStateQueueAuthenticatedReplayCheckpoint(item)).toEqual(item);
    }
  });

  it("rejects forged terminal embedding and structurally extended/reordered deltas", () => {
    const root = outRef("0");
    const checkpoint = derive({
      sequence: 1,
      queueDelta: {
        previousLength: 2,
        nextLength: 1,
        consumedNodes: [
          { headerHash: null, nextHeaderHash: header1, outRef: root },
          { headerHash: header1, nextHeaderHash: null, outRef: outRef("1") },
        ],
        producedNodes: [
          { headerHash: null, nextHeaderHash: null, outRef: `${h32("1")}#0` },
        ],
      },
      value: mergeRedeemer(root),
      spentInputOutRefs: [root, outRef("1")],
    });
    expect(
      parseStateQueueAuthenticatedReplayCheckpoint({
        ...checkpoint,
        terminalTransition: null,
      }),
    ).toBeNull();
    expect(
      parseStateQueueAuthenticatedReplayCheckpoint({
        ...checkpoint,
        queueDelta: {
          ...checkpoint.queueDelta,
          consumedNodes: [...checkpoint.queueDelta.consumedNodes].reverse(),
        },
      }),
    ).toBeNull();
    expect(
      parseStateQueueAuthenticatedReplayCheckpoint({
        ...checkpoint,
        trusted: true,
      }),
    ).toBeNull();
  });

  it("rejects malformed non-null mint redeemer, malformed non-null terminalTransition, and self-referential datum_update", () => {
    const node = (ref: string) => ({
      headerHash: header1,
      nextHeaderHash: null,
      outRef: ref,
    });
    const h1Ref = outRef("1");
    const update = derive({
      sequence: 3,
      queueDelta: {
        previousLength: 2,
        nextLength: 2,
        consumedNodes: [node(h1Ref)],
        producedNodes: [node(`${h32("3")}#0`)],
      },
      spentInputOutRefs: [h1Ref],
      withPolicy: false,
    });
    for (const bad of [
      { ...update, stateQueueMintRedeemer: { bogus: "redeemer" } },
      { ...update, terminalTransition: { bogus: "transition" } },
    ]) {
      expect(parseStateQueueAuthenticatedReplayCheckpoint(bad)).toBeNull();
    }
    const self = node(`${h32("9")}#0`);
    expect(
      deriveRaw({
        sequence: 9,
        withPolicy: false,
        spentInputOutRefs: [self.outRef],
        queueDelta: {
          previousLength: 2,
          nextLength: 2,
          consumedNodes: [self],
          producedNodes: [self],
        },
      }),
    ).toBeNull();
  });
});
