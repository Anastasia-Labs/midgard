import type { RetainedDaPayloadSource } from "@al-ft/midgard-fault-proofs/transition-trace/fetch";
import type { FraudProofRawL1Transaction } from "@al-ft/midgard-fault-proofs/workflow/raw-l1-snapshot";
import { assertWatcherStateQueueObservation } from "@al-ft/midgard-replica/state-queue";
import { type WatcherAuthenticatedStateQueueObservation } from "@al-ft/midgard-replica/state-queue";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import * as SDKFraudProof from "@al-ft/midgard-sdk/fraud-proof";
import {
  CML,
  coreToTxOutput,
  Data,
  type LucidEvolution,
  type UTxO,
} from "@lucid-evolution/lucid";

import type { VerifiedWatcherDeploymentIdentity } from "../runtime/deployment-identity.parse-trust-roots.js";
import { assertVerifiedWatcherDeploymentIdentity } from "../runtime/deployment-identity.verify-watcher-user-event-script-binding.js";
import {
  observationPoint,
  readAtPoint,
  unitHistoryTransactions,
  type WatcherAvailabilityL1,
} from "./follower-reads.js";

type DecodedTransaction = Readonly<{
  outputs: UTxO[];
  /** The outrefs the transaction spends. */
  spent: string[];
  ttl: bigint | undefined;
}>;

const decodeTransaction = (
  transaction: FraudProofRawL1Transaction,
): DecodedTransaction => {
  const body = CML.TransactionBody.from_cbor_hex(transaction.bodyCbor);
  try {
    const outs = body.outputs();
    try {
      const inputs = body.inputs();
      try {
        return {
          outputs: Array.from({ length: outs.len() }, (_, outputIndex) => {
            const rawOut = outs.get(outputIndex);
            let output: ReturnType<typeof coreToTxOutput>;
            try {
              output = coreToTxOutput(rawOut);
            } finally {
              rawOut.free();
            }
            // The ledger admits equivalent CBOR encodings. Re-encode the decoded
            // Plutus Data before passing it to the SDK's canonical wire codecs.
            return {
              ...output,
              ...(output.datum == null
                ? {}
                : { datum: Data.to(Data.from(output.datum)) }),
              txHash: transaction.txHash,
              outputIndex,
            };
          }),
          spent: Array.from({ length: inputs.len() }, (_, index) => {
            const input = inputs.get(index);
            try {
              const txId = input.transaction_id();
              try {
                return `${txId.to_hex()}#${input.index().toString()}`;
              } finally {
                txId.free();
              }
            } finally {
              input.free();
            }
          }),
          ttl: body.ttl(),
        };
      } finally {
        inputs.free();
      }
    } finally {
      outs.free();
    }
  } finally {
    body.free();
  }
};
const ref = (utxo: Pick<UTxO, "txHash" | "outputIndex">) =>
  `${utxo.txHash}#${utxo.outputIndex}`;

/** Pure history decoding; only the concrete source below admits its provenance. */
export const reconstructWatcherAvailabilityPublishedPayload = async (input: {
  headerHash: string;
  terminalCommitment: string;
  deploymentIdentity: string;
  availabilityAddress: string;
  availabilityPolicyId: string;
  stateQueuePolicyId: string;
  parameters: SDKDa.DaAvailabilityParameters;
  readHistory(unit: string): Promise<readonly FraudProofRawL1Transaction[]>;
  slotToUnixTime(slot: number): number;
}): Promise<Buffer> => {
  const decodedByTxHash = new Map<string, DecodedTransaction>();
  const decode = (transaction: FraudProofRawL1Transaction) => {
    let decoded = decodedByTxHash.get(transaction.txHash);
    if (decoded === undefined) {
      decoded = decodeTransaction(transaction);
      decodedByTxHash.set(transaction.txHash, decoded);
    }
    return decoded;
  };
  const history = await input.readHistory(
    input.stateQueuePolicyId +
      SDK.STATE_QUEUE_NODE_ASSET_NAME_PREFIX +
      input.headerHash,
  );
  const address = input.availabilityAddress;
  const policy = input.availabilityPolicyId;
  // OpenChallenge creates exactly one ChallengeRecordV1 output (the DACH
  // token plus the record datum) naming this header. Later transactions in
  // the node's history re-output the node, never a second record.
  let opened:
    | {
        transaction: FraudProofRawL1Transaction;
        output: UTxO;
        record: SDKDa.DaAvailabilityChallengeRecord;
      }
    | undefined;
  for (const transaction of history) {
    for (const output of decode(transaction).outputs) {
      if (
        output.address !== address ||
        output.datum == null ||
        !Object.keys(output.assets).some((unit) =>
          unit.startsWith(
            policy + SDKDa.DA_AVAILABILITY_CHALLENGE_ASSET_NAME_PREFIX,
          ),
        )
      )
        continue;
      const record = SDKDa.parseDaAvailabilityChallengeRecordCbor(
        output.datum,
        input.parameters,
      );
      if (record.commitment.header_hash !== input.headerHash) continue;
      if (output.assets[policy + record.challenge_asset_name] !== 1n)
        throw new Error(
          "Challenge record output does not carry its own DACH identity",
        );
      if (opened !== undefined)
        throw new Error("Canonical history repeats challenge record creation");
      opened = { transaction, output, record };
    }
  }
  if (opened === undefined)
    throw new Error(
      "Published header has no canonical challenge-record history",
    );
  const record = opened.record;
  if (
    record.commitment.deployment_identity !== input.deploymentIdentity ||
    SDKDa.daAvailabilityPublishedTerminalCommitment(record.commitment) !==
      input.terminalCommitment
  ) {
    throw new Error(
      "Published queue commitment differs from canonical challenge history",
    );
  }
  // The DACH identity derives from the challenger funding input OpenChallenge
  // consumed; exactly one spent input may derive it.
  const fundingInputs = decode(opened.transaction).spent.filter((outRef) => {
    const [transactionId, outputIndex] = outRef.split("#");
    return (
      SDKDa.daAvailabilityChallengeAssetName({
        transactionId: transactionId!,
        outputIndex: BigInt(outputIndex!),
      }) === record.challenge_asset_name
    );
  });
  if (fundingInputs.length !== 1)
    throw new Error(
      "Challenge history has no unique challenger funding input for its DACH identity",
    );
  const [transactionId, outputIndex] = fundingInputs[0]!.split("#");
  const challengeRecord: SDKDa.DaAvailabilityChallengeRecordEvidence = {
    datumCborHex: opened.output.datum!,
    challengerFundingOutRef: {
      transactionId: transactionId!,
      outputIndex: BigInt(outputIndex!),
    },
    recordOutputOutRef: SDK.outputReferenceFromUTxO(opened.output),
  };
  const trancheEntries = record.commitment.tranche_descriptors.map(
    (descriptor) => ({
      descriptor,
      unit:
        policy +
        SDKDa.daAvailabilityTrancheAssetName({
          challengeAssetName: record.challenge_asset_name,
          trancheIndex: Number(descriptor.tranche_index),
        }),
    }),
  );
  const trancheHistories = await Promise.all(
    trancheEntries.map(({ unit }) => input.readHistory(unit)),
  );
  const tranches: SDKDa.DaAvailabilityTrancheEvidence[] = [];
  for (let idx = 0; idx < trancheEntries.length; idx += 1) {
    const { descriptor, unit } = trancheEntries[idx]!;
    const spenders = new Map<string, FraudProofRawL1Transaction[]>();
    for (const transaction of trancheHistories[idx]!) {
      for (const outRef of new Set(decode(transaction).spent)) {
        const spending = spenders.get(outRef);
        if (spending === undefined) spenders.set(outRef, [transaction]);
        else spending.push(transaction);
      }
    }
    const initial = decode(opened.transaction).outputs.filter(
      (output) => output.address === address && output.assets[unit] === 1n,
    );
    if (initial.length !== 1)
      throw new Error("Challenge has no unique initial tranche output");
    let thread = initial[0]!;
    let state:
      | ReturnType<typeof SDKDa.parseDaAvailabilityTrancheDatumCbor>
      | undefined;
    const publications: SDKDa.DaAvailabilityTrancheEvidence["publications"][number][] =
      [];
    const visited = new Set<string>();
    while (true) {
      if (thread.datum == null || visited.has(ref(thread)))
        throw new Error("L1 tranche history is malformed or cyclic");
      visited.add(ref(thread));
      state ??= SDKDa.parseDaAvailabilityTrancheDatumCbor(thread.datum);
      if ("Receipt" in state) break;
      const successors = spenders.get(ref(thread)) ?? [];
      if (successors.length !== 1)
        throw new Error(
          "Published tranche has missing or conflicting canonical successor",
        );
      const transaction = decode(successors[0]!);
      const next = transaction.outputs.filter(
        (output) => output.address === address && output.assets[unit] === 1n,
      );
      if (next.length !== 1 || next[0]!.datum == null)
        throw new Error(
          "Published tranche was settled without complete public bytes",
        );
      thread = next[0]!;
      state = SDKDa.parseDaAvailabilityTrancheDatumCbor(thread.datum!);
      const carrierIndex =
        "Active" in state
          ? state.Active.latest_carrier_output_index
          : state.Receipt.terminal_carrier_output_index;
      if (carrierIndex === null)
        throw new Error(
          "Published tranche continuation lacks its carrier index",
        );
      const carrier = transaction.outputs[Number(carrierIndex)];
      if (
        carrier?.address !== address ||
        carrier.datum == null ||
        Object.keys(carrier.assets).some((unit) => unit !== "lovelace")
      ) {
        throw new Error(
          "Canonical publication carrier is not the exact protected output",
        );
      }
      const { ttl } = transaction;
      if (ttl === undefined || ttl > BigInt(Number.MAX_SAFE_INTEGER))
        throw new Error("Canonical publication lacks bounded validity");
      publications.push({
        publication: SDKDa.parseDaAvailabilityPublicationDatumCbor(
          carrier.datum,
          record.commitment.response_geometry,
          descriptor,
        ),
        carrierOutputIndex: carrierIndex,
        // The ledger ttl is the EXCLUSIVE upper validity end; the validator
        // and the SDK builder bound publications by the inclusive upper,
        // ttl - 1 ms.
        inclusiveValidityUpper: BigInt(input.slotToUnixTime(Number(ttl))) - 1n,
      });
    }
    tranches.push({ descriptor, publications });
  }
  return Buffer.from(
    SDKDa.reconstructDaAvailabilityPayload({
      challengeRecord,
      parameters: input.parameters,
      tranches,
    }),
  );
};

/**
 * Reconstruct public bytes from spent carrier history, read from the
 * watcher's chain follower; no operator storage is consulted.
 * `minimumConfirmationDepth` is 1 when the observation is the tip view, and
 * the deployment's release depth otherwise.
 */
export const createWatcherL1AvailabilityPayloadSource = (input: {
  identity: VerifiedWatcherDeploymentIdentity;
  deployment: SDKDa.DaAvailabilityDeployment;
  l1: WatcherAvailabilityL1;
  minimumConfirmationDepth: number;
  lucid: Pick<LucidEvolution, "slotToUnixTime">;
  currentObservation(): WatcherAuthenticatedStateQueueObservation | null;
  scope?: SDKDa.DaAvailabilityReadScope;
}): RetainedDaPayloadSource => {
  assertVerifiedWatcherDeploymentIdentity(input.identity);
  const { minimumConfirmationDepth } = input;
  if (
    !Number.isSafeInteger(minimumConfirmationDepth) ||
    minimumConfirmationDepth < 1
  )
    throw new Error("L1 payload history depth must be positive");
  const sourceId = `watcher-l1-availability/${input.identity.hubOraclePolicyId}`;
  const sourcePeerId = "cardano-l1";
  const cache = new Map<
    string,
    { terminalCommitment: string; payload: Buffer }
  >();
  const source: RetainedDaPayloadSource = {
    sourceId,
    fetchPayloadByHeaderHash: async (headerHash) => {
      input.scope?.assertCurrent();
      const observation = input.currentObservation();
      if (observation === null) return { ok: false, sourceId, attempts: [] };
      assertWatcherStateQueueObservation(observation);
      if (
        observation.hubOraclePolicyId !== input.identity.hubOraclePolicyId ||
        BigInt(observation.nativePoint.finalityDepth) <
          BigInt(minimumConfirmationDepth)
      ) {
        throw new Error(
          "L1 payload history requires the authenticated deployment observation",
        );
      }
      const header = observation.finalizedHeaders.find(
        (header) => header.headerHash === headerHash,
      );
      if (
        header === undefined ||
        header.availabilityChallenge === null ||
        !("Published" in header.availabilityChallenge)
      ) {
        return { ok: false, sourceId, attempts: [] };
      }
      const terminalCommitment =
        header.availabilityChallenge.Published.terminal_commitment;
      const finalizedSet = new Set(
        observation.finalizedHeaders.map((h) => h.headerHash),
      );
      for (const cachedHeader of cache.keys()) {
        if (!finalizedSet.has(cachedHeader)) cache.delete(cachedHeader);
      }
      let payload =
        cache.get(headerHash)?.terminalCommitment === terminalCommitment
          ? cache.get(headerHash)!.payload
          : undefined;
      if (payload === undefined) {
        const point = observationPoint(observation);
        payload = await readAtPoint(input.l1, point, input.scope, async () =>
          reconstructWatcherAvailabilityPublishedPayload({
            headerHash,
            terminalCommitment,
            deploymentIdentity: input.deployment.hubOraclePolicyId,
            availabilityAddress:
              input.deployment.contracts.availabilityChallenge
                .spendingScriptAddress,
            availabilityPolicyId:
              input.deployment.contracts.availabilityChallenge.policyId,
            stateQueuePolicyId: input.deployment.contracts.stateQueue.policyId,
            parameters: input.deployment.parameters,
            readHistory: async (unit) =>
              await unitHistoryTransactions(
                input.l1.reads,
                unit,
                point,
                minimumConfirmationDepth,
              ),
            slotToUnixTime: input.lucid.slotToUnixTime,
          }),
        );
      }
      input.scope?.assertCurrent();
      if (
        input.currentObservation()?.observationDigest !==
        observation.observationDigest
      ) {
        throw new Error(
          "L1 availability observation changed during reconstruction",
        );
      }
      // Each cached value still requires a matching admitted Published marker on use.
      cache.set(headerHash, { terminalCommitment, payload });
      return {
        ok: true,
        sourceId,
        sourcePeerId,
        payloadEnvelopeCbor: Buffer.from(payload),
        attempts: [],
        provenance: SDKFraudProof.assertSecurityGradeEvidence(
          SDKFraudProof.admitEvidenceProvenance({
            provenance: {
              trustClass: "public_or_permissionless_da",
              sourceId: `${sourceId}/${sourcePeerId}`,
              grade: "security",
            },
          }),
        ),
      };
    },
  };
  return source;
};
