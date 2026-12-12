import { Effect } from "effect";

import { LedgerColumns } from "../ledger.js";
import { reject } from "../phase-a.validate-input-sets.js";
import {
  PhaseAValidatedTx,
  PhaseBConfig,
  RejectCodes,
  RejectedTx,
} from "../types.js";
import {
  buildConflictComponents,
  buildNodes,
  type CandidateDecision,
  type CandidateNode,
  type CandidateStatus,
  cascadeRejectDescendants,
  orderCandidateRounds,
} from "./candidate-graph.js";
import {
  buildState,
  getStateValue,
  makeEmptyStatePatch,
  materializeStatePatch,
  type PhaseBResultWithPatch,
  type PreState,
} from "./utxo-state.js";
import { validateCandidateAgainstState } from "./validate-candidate.js";
import { validatePlainComponentAgainstState } from "./validate-plain-component.js";

/**
 * Validates candidates sequentially, as Cardano applies a block: every spent
 * and reference input resolves against the ledger state immediately before
 * its own transaction. Candidates run in rounds of in-block dependency depth
 * (a producer precedes every spender and referencer of its outputs) and, in
 * a round, in candidate order; of a referencer and a spender of the same
 * out-ref, the earlier one decides and the other sees that decision.
 *
 * `accepted` is returned in exactly that application order, so a block that
 * commits `accepted` in order replays to the same verdicts.
 */
export const runPhaseBValidationWithPatch = (
  phaseACandidates: readonly PhaseAValidatedTx[],
  preStateEntries: PreState,
  config: PhaseBConfig,
): Effect.Effect<PhaseBResultWithPatch, Error> =>
  Effect.gen(function* () {
    const accepted: PhaseAValidatedTx[] = [];
    const rejected: RejectedTx[] = [];
    const statePatch = makeEmptyStatePatch();

    if (phaseACandidates.length === 0) {
      return {
        accepted,
        rejected,
        statePatch: materializeStatePatch(statePatch),
      };
    }

    const nodes = buildNodes(phaseACandidates);
    const { rounds, cycleNodes } = orderCandidateRounds(nodes);

    const statusByIndex: CandidateStatus[] = Array.from(
      { length: nodes.length },
      () => "pending",
    );

    for (const cycleNode of cycleNodes) {
      statusByIndex[cycleNode.index] = "rejected";
      rejected.push(
        reject(
          cycleNode.candidate.ledgerTx.txId,
          RejectCodes.DependencyCycle,
          "transaction is part of a dependency cycle",
          "resolveInputs",
        ),
      );
    }

    const decisionByIndex = new Array<CandidateDecision>(nodes.length);
    const baseState = buildState(preStateEntries);
    const spentByAccepted = new Set<string>();
    const stateValue = (outRefHex: string): Buffer | undefined =>
      getStateValue(baseState, statePatch, outRefHex);

    for (const round of rounds) {
      // Rejection can retire descendants before their round.
      const readyNodes =
        rejected.length === 0
          ? round
          : round.filter((node) => statusByIndex[node.index] === "pending");

      if (readyNodes.length === 0) {
        continue;
      }

      const components = buildConflictComponents(readyNodes);
      const effectfulComponents: CandidateNode[][] = [];
      for (const component of components) {
        const decisions = validatePlainComponentAgainstState(
          component,
          stateValue,
          spentByAccepted,
          statusByIndex,
          config,
        );
        if (decisions === undefined) {
          effectfulComponents.push(component);
        } else {
          for (const decision of decisions)
            decisionByIndex[decision.index] = decision;
        }
      }
      yield* Effect.forEach(
        effectfulComponents,
        (component) =>
          Effect.gen(function* () {
            const componentSpent = new Set<string>();
            const spent = {
              has: (outRefHex: string): boolean =>
                componentSpent.has(outRefHex) || spentByAccepted.has(outRefHex),
            };
            const componentStateValue = (
              outRefHex: string,
            ): Buffer | undefined =>
              spent.has(outRefHex) ? undefined : stateValue(outRefHex);
            for (const node of component) {
              if (statusByIndex[node.index] !== "pending") continue;
              const decision = yield* validateCandidateAgainstState(
                node,
                componentStateValue,
                spent,
                config,
              );
              decisionByIndex[node.index] = decision;
              if (decision.accepted) {
                for (const outRef of node.spentOutRefs) {
                  componentSpent.add(outRef);
                }
              }
            }
          }),
        {
          discard: true,
          concurrency:
            config.bucketConcurrency <= 0
              ? "unbounded"
              : config.bucketConcurrency,
        },
      );
      // The ready nodes are already in candidate order, regardless of
      // which component or evaluator finished first.
      for (const node of readyNodes) {
        const decision = decisionByIndex[node.index];
        if (statusByIndex[node.index] !== "pending") {
          continue;
        }

        if (!decision.accepted) {
          statusByIndex[node.index] = "rejected";
          if (decision.rejection !== undefined) {
            rejected.push(decision.rejection);
          }
          cascadeRejectDescendants(nodes, node.index, statusByIndex, rejected);
          continue;
        }

        statusByIndex[node.index] = "accepted";
        accepted.push(node.candidate);

        for (const outRefHex of node.candidate.graph.spentOutRefHexes) {
          spentByAccepted.add(outRefHex);
          statePatch.deletedOutRefs.add(outRefHex);
          statePatch.upsertedOutRefs.delete(outRefHex);
        }
        for (const produced of node.candidate.graph.produced) {
          const outRefHex = produced[LedgerColumns.OUTREF].toString("hex");
          statePatch.upsertedOutRefs.set(
            outRefHex,
            Buffer.from(produced[LedgerColumns.OUTPUT]),
          );
          statePatch.deletedOutRefs.delete(outRefHex);
        }
      }
    }

    for (const node of nodes) {
      if (statusByIndex[node.index] === "pending") {
        statusByIndex[node.index] = "rejected";
        rejected.push(
          reject(
            node.candidate.ledgerTx.txId,
            RejectCodes.DependsOnRejectedTx,
            "dependency chain unresolved due to rejected ancestor",
            "resolveInputs",
          ),
        );
      }
    }

    return {
      accepted,
      rejected,
      statePatch: materializeStatePatch(statePatch),
    };
  });
