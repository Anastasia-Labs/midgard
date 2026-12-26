/**
 * Wave-1 `StructuredDataCarriage` commitment, compact datum, thread authentication,
 * and yield checkpoint helpers for `transition_trace`.
 */

import { computeHash32 } from "@al-ft/midgard-core/codec/hash";
import {
  aikenSerialisedPlutusDataCborPreservingMapOrder,
  plutusConstrFieldCbor,
} from "@al-ft/midgard-core/plutus-data-cbor";
import { requireReferenceInputIndex } from "@al-ft/midgard-sdk/core";
import {
  isStructuredTransitionTraceProofCommitment,
  TransitionTraceCarriedDirectStepDatum,
  TransitionTraceCarriedL1EventStepDatum,
  TransitionTraceCarriedYieldFinalSpendRedeemer,
  type TransitionTraceFinalState,
  TransitionTraceProofCommitmentDatum,
  transitionTraceProofCommitmentHash,
  TransitionTraceStructuredEvidence,
  type TransitionTraceStructuredFinalState,
  TransitionTraceStructuredProofCommitmentDatum,
  TransitionTraceYieldFinalSpendRedeemer,
} from "@al-ft/midgard-sdk/fraud-proof";
import {
  Constr,
  Data,
  type RedeemerContext,
  type UTxO,
} from "@lucid-evolution/lucid";

import { transitionTraceError } from "./errors.js";
import { initialTransitionTraceState } from "./phases.js";
import { transitionTraceProofChunks } from "./proof-carriage.js";
import {
  readTransitionProof,
  transitionProofCbor,
  type TransitionProofInput,
} from "./proof-material.js";
import { transitionTraceFinalIndex } from "./submit.make-transition-trace-final-spend-redeemer.js";

export {
  planTransitionTraceStructuredCarriage,
  resolveStructuredDataTreeLocally,
  resolveTransitionProofStepCarriage,
  resolveTransitionTraceStructuredCarriage,
  type TransitionTraceStructuredCarriagePlan,
} from "./structured-carriage.plan.js";

/** Thresholds above which `route_v1` auto-switches to Arm 1 (`StructuredCarriage`). */
export const TRANSITION_TRACE_STRUCTURED_DIRECT_BYTES_THRESHOLD = 7_000;
export const TRANSITION_TRACE_STRUCTURED_CHUNKED_DIRECT_BYTES_THRESHOLD = 14_500;
export const TRANSITION_TRACE_STRUCTURED_YIELD_BYTES_THRESHOLD = 16_000;
export const TRANSITION_TRACE_STRUCTURED_DIRECT_MPF_STEPS_THRESHOLD = 32;
export const TRANSITION_TRACE_STRUCTURED_CHUNKED_MPF_STEPS_THRESHOLD = 64;
export const TRANSITION_TRACE_STRUCTURED_YIELD_MPF_STEPS_THRESHOLD = 96;

const constr0FromFieldCbors = (fields: readonly string[]): string =>
  aikenSerialisedPlutusDataCborPreservingMapOrder(
    fields.length === 0 ? "d87980" : `d8799f${fields.join("")}ff`,
  );

/** Witness tag of an L1-event fault: `0n` Deposit, `1n` Withdrawal, `2n` ForcedTransaction. */
export const l1EventWitnessTag = (proofInput: TransitionProofInput): bigint => {
  const { fault } = readTransitionProof(proofInput);
  if ("OmittedDueL1Event" in fault) {
    const w = fault.OmittedDueL1Event.witness;
    if ("OmittedDueDeposit" in w) return 0n;
    if ("OmittedDueWithdrawal" in w) return 1n;
    return 2n;
  }
  if ("OutOfWindowSourceEvent" in fault) {
    const w = fault.OutOfWindowSourceEvent.witness;
    if ("OutOfWindowDeposit" in w) return 0n;
    if ("OutOfWindowWithdrawal" in w) return 1n;
    return 2n;
  }
  throw new Error("l1EventWitnessTag requires an L1-event transition fault");
};

/**
 * Exact TypeScript twin of `TransitionTrace.Proof.pyieldStructuredCommitment`:
 * computes the 32-byte structured commitment stored in `proof_commitment = Constr 1 [B hash]`
 * for yield finals (`ValidDepositTransition`, `L2TransactionTransition`, `ValidForcedTransactionTransition`).
 */
export const computeYieldStructuredCommitment = (
  proofInput: TransitionProofInput,
): string => {
  const proof = readTransitionProof(proofInput);
  if (!("InvalidOneStepTransition" in proof.fault)) {
    throw new Error(
      "computeYieldStructuredCommitment requires InvalidOneStepTransition",
    );
  }
  const witness = proof.fault.InvalidOneStepTransition.witness;
  const wTag =
    "ValidDepositTransition" in witness
      ? 3n
      : "L2TransactionTransition" in witness
        ? 4n
        : "ValidForcedTransactionTransition" in witness
          ? 5n
          : null;
  if (wTag === null) {
    throw new Error(
      "computeYieldStructuredCommitment requires a yield one-step transition witness",
    );
  }
  const proofCbor = aikenSerialisedPlutusDataCborPreservingMapOrder(
    transitionProofCbor(proofInput),
  );
  const hashD = plutusConstrFieldCbor(proofCbor, [0]);
  const headerD = plutusConstrFieldCbor(proofCbor, [1]);
  const wD = plutusConstrFieldCbor(proofCbor, [2, 0]);
  const tpStepD = plutusConstrFieldCbor(wD, [0, 5]);
  const srcKeyD = plutusConstrFieldCbor(wD, [2, 4]);
  const srcValHex = Data.from(plutusConstrFieldCbor(wD, [2, 5]));
  if (typeof srcValHex !== "string") {
    throw new Error(
      "Yield source membership value is not a Plutus Data bytestring",
    );
  }
  const srcValHashD = Data.to(
    computeHash32(Buffer.from(srcValHex, "hex")).toString("hex"),
  );
  const fields: string[] = [
    hashD,
    headerD,
    Data.to(wTag),
    tpStepD,
    srcKeyD,
    srcValHashD,
  ];
  if (wTag === 3n) {
    const projKeyD = plutusConstrFieldCbor(wD, [3, 0]);
    const projValHex = Data.from(plutusConstrFieldCbor(wD, [3, 1]));
    if (typeof projValHex !== "string") {
      throw new Error(
        "Deposit projection value is not a Plutus Data bytestring",
      );
    }
    const projValHashD = Data.to(
      computeHash32(Buffer.from(projValHex, "hex")).toString("hex"),
    );
    fields.push(projKeyD, projValHashD);
  }
  const commitPreimage = constr0FromFieldCbors(fields);
  return computeHash32(Buffer.from(commitPreimage, "hex")).toString("hex");
};

/** Initial 21-field yield state carrying `proof_commitment = Constr 1 [B structCommit32]`. */
export const initialStructuredTransitionTraceState = (
  proofInput: TransitionProofInput,
): TransitionTraceStructuredFinalState => ({
  ...initialTransitionTraceState(proofInput),
  proof_commitment: {
    StructuredCommitment: {
      hash: computeYieldStructuredCommitment(proofInput),
    },
  },
});

/**
 * Compact route output datum produced by `route_v1` Arm 1 (`StructuredCarriage`):
 * - Direct finals `0, 1, 2, 3, 7`: `Some(Constr 1 [B headerHash28])`
 * - L1-event final `6`: `Some(Constr 1 [B headerHash28, I wTag])`
 * - Yield finals `4, 5`: `Some(final_yield.State { proof_commitment = Constr 1 [B structCommit32] })`
 */
export const transitionTraceStructuredRouteDatum = (
  proofInput: TransitionProofInput,
  prover: string,
): string => {
  const proof = readTransitionProof(proofInput);
  const index = transitionTraceFinalIndex(proof);
  if (index === 4 || index === 5) {
    return Data.to(
      {
        fraud_prover: prover,
        data: initialStructuredTransitionTraceState(proofInput),
      },
      TransitionTraceStructuredProofCommitmentDatum,
    );
  }
  if (index === 6) {
    return Data.to(
      {
        fraud_prover: prover,
        data: {
          CarriedL1Event: {
            challenged_header_hash: proof.challenged_header_hash,
            witness_tag: l1EventWitnessTag(proof),
          },
        },
      },
      TransitionTraceCarriedL1EventStepDatum,
    );
  }
  return Data.to(
    {
      fraud_prover: prover,
      data: {
        CarriedHeaderHash: {
          challenged_header_hash: proof.challenged_header_hash,
        },
      },
    },
    TransitionTraceCarriedDirectStepDatum,
  );
};

/** Counts total MPF proof steps carried inside a `TransitionFaultProof`. */
export const transitionTraceProofMpfStepCount = (
  proofInput: TransitionProofInput,
): number => {
  const proof = readTransitionProof(proofInput);
  let total = 0;
  const walk = (value: unknown): void => {
    if (value === null || value === undefined || typeof value !== "object") {
      return;
    }
    if (Array.isArray(value)) {
      for (const item of value) walk(item);
      return;
    }
    if (value instanceof Map) {
      for (const [k, v] of value) {
        walk(k);
        walk(v);
      }
      return;
    }
    for (const [k, v] of Object.entries(value)) {
      if (
        (k === "proof" || k === "delete_proof" || k === "insert_proof") &&
        Array.isArray(v)
      ) {
        total += v.length;
      } else {
        walk(v);
      }
    }
  };
  walk(proof.fault);
  return total;
};

/** Auto-selection predicate for `route_v1` Arm 1 (`StructuredCarriage`). */
export const transitionTraceProofNeedsStructuredCarriage = (
  proofInput: TransitionProofInput,
): boolean => {
  const index = transitionTraceFinalIndex(proofInput);
  const bytes = transitionProofCbor(proofInput).length / 2;
  const steps = transitionTraceProofMpfStepCount(proofInput);
  if (index === 4 || index === 5) {
    return (
      bytes > TRANSITION_TRACE_STRUCTURED_YIELD_BYTES_THRESHOLD ||
      steps > TRANSITION_TRACE_STRUCTURED_YIELD_MPF_STEPS_THRESHOLD
    );
  }
  if (index === 2 || index === 6) {
    return (
      bytes > TRANSITION_TRACE_STRUCTURED_CHUNKED_DIRECT_BYTES_THRESHOLD ||
      steps > TRANSITION_TRACE_STRUCTURED_CHUNKED_MPF_STEPS_THRESHOLD
    );
  }
  return (
    bytes > TRANSITION_TRACE_STRUCTURED_DIRECT_BYTES_THRESHOLD ||
    steps > TRANSITION_TRACE_STRUCTURED_DIRECT_MPF_STEPS_THRESHOLD
  );
};

/** Detects whether a routed transition-trace thread UTxO carries a Wave-1 compact/structured state (`Constr 1`). */
export const isStructuredTransitionThreadDatum = (
  datumCbor: string,
  finalIndex: number,
): boolean => {
  const outer = Data.from(datumCbor);
  if (!(outer instanceof Constr) || outer.fields.length < 2) return false;
  const opt = outer.fields[1];
  if (!(opt instanceof Constr) || opt.index !== 0 || opt.fields.length !== 1) {
    return false;
  }
  const state = opt.fields[0];
  if (!(state instanceof Constr)) return false;
  if (finalIndex === 4 || finalIndex === 5) {
    const commit = state.fields[2];
    return commit instanceof Constr && commit.index === 1;
  }
  return state.index === 1;
};

/**
 * Authenticates a routed transition-trace thread datum (legacy Arm 0 OR Wave-1 Arm 1),
 * returning its normalized yield checkpoint state (when `finalIndex` is 4 or 5) and
 * whether it uses `StructuredCarriage`. Throws `transitionTraceError("submissionRejected", ...)` on mismatch.
 */
export const authenticateTransitionThreadDatum = ({
  datumCbor,
  finalIndex,
  proofInput,
  prover,
  legacyRouteDatum,
}: {
  readonly datumCbor: string;
  readonly finalIndex: number;
  readonly proofInput: TransitionProofInput;
  readonly prover: string;
  readonly legacyRouteDatum: string;
}): {
  readonly structured: boolean;
  readonly checkpoint: {
    readonly fraud_prover: string;
    readonly data: TransitionTraceFinalState;
  } | null;
} => {
  const structured = isStructuredTransitionThreadDatum(datumCbor, finalIndex);
  if (finalIndex === 4 || finalIndex === 5) {
    const parsed = Data.from(
      datumCbor,
      TransitionTraceStructuredProofCommitmentDatum,
    );
    const expectedKind = initialTransitionTraceState(proofInput).kind;
    const expectedHash = structured
      ? computeYieldStructuredCommitment(proofInput)
      : transitionTraceProofChunks(proofInput).hash;
    if (
      parsed.fraud_prover !== prover ||
      parsed.data === null ||
      isStructuredTransitionTraceProofCommitment(
        parsed.data.proof_commitment,
      ) !== structured ||
      transitionTraceProofCommitmentHash(parsed.data.proof_commitment) !==
        expectedHash ||
      parsed.data.kind !== expectedKind
    ) {
      throw transitionTraceError(
        "submissionRejected",
        "Transition-trace routed thread changed its prover or proof commitment.",
      );
    }
    return {
      structured,
      checkpoint: {
        fraud_prover: parsed.fraud_prover,
        data: {
          ...parsed.data,
          proof_commitment: { hash: expectedHash },
        },
      },
    };
  }
  const expectedDatum = structured
    ? transitionTraceStructuredRouteDatum(proofInput, prover)
    : legacyRouteDatum;
  if (
    aikenSerialisedPlutusDataCborPreservingMapOrder(datumCbor) !==
    aikenSerialisedPlutusDataCborPreservingMapOrder(expectedDatum)
  ) {
    throw transitionTraceError(
      "submissionRejected",
      "Transition-trace routed thread changed its prover or proof commitment.",
    );
  }
  return { structured, checkpoint: null };
};

/** Encodes a yield checkpoint datum preserving `Constr 0` (legacy) or `Constr 1` (structured) commitment. */
export const encodeTransitionCheckpointDatum = (
  prover: string,
  state: TransitionTraceFinalState,
  structured: boolean,
): string =>
  structured
    ? Data.to(
        {
          fraud_prover: prover,
          data: {
            ...state,
            proof_commitment: {
              StructuredCommitment: { hash: state.proof_commitment.hash },
            },
          },
        },
        TransitionTraceStructuredProofCommitmentDatum,
      )
    : Data.to(
        { fraud_prover: prover, data: state },
        TransitionTraceProofCommitmentDatum,
      );

/** Encodes a yield checkpoint Continue redeemer for legacy `List<Int>` or Wave-1 `StructuredDataCarriage`. */
export const buildTransitionCheckpointRedeemerCbor = ({
  ctx,
  commonArgs,
  proofReferences,
  structuredEvidence,
}: {
  readonly ctx: RedeemerContext;
  readonly commonArgs: {
    readonly input_index: bigint;
    readonly output_index: bigint;
    readonly hub_ref_input_index: bigint;
    readonly fraud_proof_mint_redeemer_index: bigint;
    readonly yield_ref_input_indices: bigint[];
    readonly output_ref_indices: bigint[];
    readonly deposit_event_ref_index: bigint;
    readonly deposit_external_ref_index: bigint | null;
    readonly deposit_opening: Data | null;
    readonly completed_fraud_witness: Data | null;
  };
  readonly proofReferences: readonly UTxO[];
  readonly structuredEvidence?: (
    ctx: RedeemerContext,
  ) => TransitionTraceStructuredEvidence;
}): string =>
  structuredEvidence !== undefined
    ? Data.to(
        {
          Continue: [
            {
              ...commonArgs,
              proof_carrier: Data.from(
                Data.to(
                  structuredEvidence(ctx),
                  TransitionTraceStructuredEvidence,
                ),
              ),
            },
          ],
        },
        TransitionTraceCarriedYieldFinalSpendRedeemer,
      )
    : Data.to(
        {
          Continue: [
            {
              ...commonArgs,
              proof_ref_indices: proofReferences.map((utxo) =>
                requireReferenceInputIndex(ctx, utxo, "transition proof chunk"),
              ),
            },
          ],
        },
        TransitionTraceYieldFinalSpendRedeemer,
      );
