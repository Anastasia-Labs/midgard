import { deriveSpendInputSignerMissingAuthenticatedSource } from "../src/spend-input-signer-missing/authenticated-workflow.derive-spend-input-signer-missing-authenticated-source.js";
import {
  deriveSpendInputSignerMissingEvidenceFromCompleteReplay,
  type SpendInputSignerMissingEvidence,
} from "../src/spend-input-signer-missing/spend-input-signer-missing.js";
import { completeCanonicalReplayPredecessorStoreLedger } from "../src/workflow/complete-replay.admit-complete-canonical-replay-predecessor.js";
import { CHRONOLOGY_SEED_VALUE } from "./helpers/input-existence-chronology-seed.js";
import {
  type ChainEvent,
  chainTransaction,
  createdBy,
  OWNED_OUTPUT,
  SEED,
  spendSignerEventChain,
} from "./helpers/spend-input-signer-event-chain.js";
import {
  commitEventChainBlock,
  publishReferences,
} from "./spend-input-signer-missing-lifecycle.commit-forced-block.js";
import { familyDriver } from "./spend-input-signer-missing-lifecycle.family-driver.js";
import {
  FAMILY,
  type Family,
  type Harness,
  recordMeasurements,
} from "./spend-input-signer-missing-lifecycle.registered-contracts.js";
import { captureEmulatorSubmission } from "./support/emulator/measurement.js";

/** Submits the pre-state step through `operation`, records its L1 byte
 * margin, and logs its cost beside its script's compiled size. */
export const measuredPreState = async <T>(
  harness: Harness,
  family: Family,
  direction: string,
  operation: () => Promise<T>,
): Promise<T> => {
  const captured = await captureEmulatorSubmission(harness.emulator, operation);
  recordMeasurements(`${direction}-step01-pre-state`, captured);
  const { executionMemory, executionSteps, completeSignedBytes } =
    captured.measurement;
  console.info(
    `[spend-input-signer-missing-pre-state] ${direction} mem=${executionMemory.toString()} cpu=${executionSteps.toString()} txBytes=${completeSignedBytes.toString()} scriptBytes=${(family.contracts.steps[1].spendingScript.script.length / 2).toString()}`,
  );
  return captured.result;
};

/** A forced transaction that applies: the seed owner spends the seed into an
 * output locked to the same key. */
export const FORCED_CREATOR: ChainEvent = {
  kind: "forced",
  verdict: "ForcedTxValid",
  signed: true,
  input: { spendInputs: [SEED], outputs: [OWNED_OUTPUT], fee: 0n },
};

/** The accepted counterpart of `FORCED_CREATOR`. */
export const ACCEPTED_CREATOR: ChainEvent = {
  kind: "normal",
  signed: true,
  input: FORCED_CREATOR.input,
};

/** A transaction spending output 0 of `creator`, a key-locked output; a
 * forced one is rejected for a missing signer on that input. */
export const spendOf = (
  creator: ChainEvent,
  signed: boolean,
  kind: "normal" | "forced",
): ChainEvent => {
  const input = {
    spendInputs: [createdBy(chainTransaction(creator))],
    fee: CHRONOLOGY_SEED_VALUE,
  };
  return kind === "normal"
    ? { kind, signed, input }
    : {
        kind,
        verdict: {
          ForcedTxInvalid: {
            reason: { SpendInputSignerMissing: { input_index: 0n } },
          },
        },
        signed,
        input,
      };
};

type ChainBlock = Pick<
  Awaited<ReturnType<typeof spendSignerEventChain>>,
  "evidence" | "context"
>;

/** The single finding the complete replay derives from `chain`'s block. */
export const chainFinding = (chain: ChainBlock) =>
  deriveSpendInputSignerMissingEvidenceFromCompleteReplay({
    block: chain.evidence,
    predecessor: completeCanonicalReplayPredecessorStoreLedger({
      evidence: chain.evidence,
      context: chain.context,
    }),
  });

/**
 * Commits `events` as one block, opens a thread over it and returns the
 * thread with the authenticated source `evidence` derives from the block.
 */
export const openChainThread = async ({
  harness,
  family,
  events,
  evidenceFor,
  label,
}: {
  readonly harness: Harness;
  readonly family: Family;
  readonly events: readonly ChainEvent[];
  readonly evidenceFor: (
    chain: Awaited<ReturnType<typeof commitEventChainBlock>>,
  ) => Promise<SpendInputSignerMissingEvidence>;
  readonly label: string;
}) => {
  const chain = await commitEventChainBlock(harness, family, events);
  const evidence = await evidenceFor(chain);
  const source = await deriveSpendInputSignerMissingAuthenticatedSource({
    block: chain.evidence,
    evidence,
  });
  const { references, certificateReference } = await publishReferences(
    harness,
    family,
    `${FAMILY}-${label}`,
    false,
  );
  const run = familyDriver(harness, family, references, certificateReference);
  const thread = await run.initThread(chain.blockOutRef);
  return { chain, evidence, source, run, thread };
};

/** The pre-state step, step 02 and, when the thread routes to it, the
 * witness scan, from the output step 01 left: the thread's terminal output. */
export const proveToTerminal = async ({
  run,
  source,
  evidence,
  threadOutRef,
}: Pick<
  Awaited<ReturnType<typeof openChainThread>>,
  "run" | "source" | "evidence"
> & { readonly threadOutRef: string }): Promise<string> => {
  const preStated = await run.step01PreState(
    threadOutRef,
    evidence,
    source.preState,
  );
  const step02 = await run.step02(
    preStated.nextThreadOutRef,
    evidence,
    source.nativeTxCompactCbor,
    source.witnessSetCompactCbor,
  );
  if (step02.stage === "terminal") return step02.nextThreadOutRef;
  return (
    await run.scanToTerminal(
      step02.nextThreadOutRef,
      evidence,
      source.nativeTxCompactCbor,
      source.witnessSetCompactCbor,
    )
  ).threadOutRef;
};

/**
 * The pre-state openings a prover could substitute on a thread over
 * `chain`'s second event, each with the seam it attacks and the validator
 * check that refuses it. Event 0 created the output event 1 spends.
 */
export const preStateSubstitutions = async ({
  chain,
  source,
  blockStartRoot,
}: Pick<Awaited<ReturnType<typeof openChainThread>>, "chain" | "source"> & {
  readonly blockStartRoot: string;
}) => {
  const creator = await chain.preStateOf(0);
  return [
    // The subject's own openings with a successor naming the block-start
    // ledger instead of the root they open.
    {
      seam: "prior_root",
      substituted: { priorRoot: blockStartRoot },
      check: /^Validator returned false$/u,
    },
    // The creator's step opens the block-start ledger, but the subject's
    // event maps to another step.
    {
      seam: "pre_state_step",
      substituted: { stepMembership: creator.stepMembership },
      check:
        /^expect and \{ transition_trace\.verify_root_membership_with_bytes\(/u,
    },
    // The creator's event and its step, a consistent pair under the
    // thread's header, open another event than the subject's.
    {
      seam: "pre_state_event",
      substituted: {
        eventMembership: creator.eventMembership,
        stepMembership: creator.stepMembership,
      },
      check:
        /^expect event_key_matches_subject_v1\(event_membership\.key, subject\)/u,
    },
    // Openings under a header that is not the thread's.
    {
      seam: "pre_state_header",
      substituted: {
        header: {
          ...source.preState.header,
          validationTracesRoot: "ff".repeat(32),
        },
      },
      check:
        /^expect utils\.serialise_and_hash_28\(header_data\) == bytearray\.drop\(/u,
    },
  ] as const;
};
