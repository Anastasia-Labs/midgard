import { readFile, stat } from "node:fs/promises";

import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import { Data, type LucidEvolution } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { availabilityValidityWindow } from "./availability-challenge.availability-validity-window.js";
import {
  assertAvailabilityCommandRemovalCapital,
  assertAvailabilityTimeoutCollateral,
  type AvailabilityCommandBuildContext,
  availabilityCommandMinimumChangeLovelace,
  type AvailabilityCommandOptions,
  availabilityTimeoutRentRefundAddress,
  liveOutRef,
  recoverAvailabilityOpenCommitment,
  required,
} from "./availability-challenge.plan-availability-command-action.js";

/**
 * Builds one availability action from the canonical snapshot: Open from the
 * queue node and the indexed commitment, Timeout from the challenge record,
 * the terminal accumulator and the DA bond pool.
 */
export const buildAvailabilityCommandTransaction = async (
  lucid: LucidEvolution,
  deployment: SDKDa.DaAvailabilityDeployment,
  context: AvailabilityCommandBuildContext,
  snapshot: SDKDa.DaAvailabilityChallengeSnapshot,
  action: SDKDa.DaAvailabilityTransactionAction,
  options: Pick<
    AvailabilityCommandOptions,
    | "headerHash"
    | "collateralOutRef"
    | "fundingOutRef"
    | "payloadFile"
    | "trancheIndex"
  >,
  actor: string,
  reservedOutRefs: ReadonlySet<string>,
): Promise<SDKDa.BuiltDaAvailabilityTransaction> => {
  const p = deployment.parameters;
  const feeLovelace =
    action === "open"
      ? p.max_open_fee_lovelace
      : action === "publish"
        ? p.max_publication_fee_lovelace
        : action === "settle"
          ? p.max_settlement_fee_lovelace
          : action === "close"
            ? p.max_close_fee_lovelace
            : p.max_timeout_fee_lovelace;
  const collateral = await liveOutRef(
    lucid,
    options.collateralOutRef,
    "--collateral-out-ref",
  );
  const protocol = required(
    lucid.config().protocolParameters,
    "live protocol parameters",
  );
  if (action === "timeout")
    assertAvailabilityTimeoutCollateral({
      parameters: p,
      collateralPercentage: protocol.collateralPercentage,
      collateral,
    });
  const liveQueue =
    action === "open" ||
    action === "timeout" ||
    action === "prune" ||
    action === "remove"
      ? await SDKStateQueue.fetchSortedStateQueueUTxOs(lucid, {
          stateQueueAddress:
            deployment.contracts.stateQueue.spendingScriptAddress,
          stateQueuePolicyId: deployment.contracts.stateQueue.policyId,
        })
      : undefined;
  if (
    liveQueue !== undefined &&
    (action === "open" ||
      action === "timeout" ||
      action === "prune" ||
      action === "remove")
  ) {
    const queue = required(snapshot.queue, "the authenticated queue header");
    const targetIndex = liveQueue.findIndex(
      ({ utxo }) =>
        utxo.txHash === queue.utxo.txHash &&
        utxo.outputIndex === queue.utxo.outputIndex,
    );
    if (targetIndex < 1)
      throw new Error(
        "Availability capital check cannot find the current challenged queue header",
      );
    const walletAddress = await lucid.wallet().address();
    const queueTopUpLovelace =
      action === "open"
        ? SDKDa.daAvailabilityOpenQueueTopUpLovelace(lucid, queue)
        : 0n;
    assertAvailabilityCommandRemovalCapital({
      action,
      parameters: p,
      remainingRemovalSteps: liveQueue.length - targetIndex,
      minimumChangeLovelace: availabilityCommandMinimumChangeLovelace(
        protocol.coinsPerUtxoByte,
        walletAddress,
      ),
      queueTopUpLovelace,
      walletAddress,
      walletUtxos: await lucid.wallet().getUtxos(),
      collateral,
      reservedOutRefs,
    });
  }
  const record = snapshot.recordDatum;
  const expiredSettlement =
    action === "settle" &&
    snapshot.tranches.some(
      ({ datum }) =>
        "Active" in datum &&
        datum.Active.descriptor.tranche_index ===
          snapshot.terminalDatum?.next_tranche_index,
    );
  if (
    expiredSettlement &&
    record &&
    BigInt(Date.now()) <= record.response_deadline
  )
    throw new Error(
      "Active availability tranches cannot settle before the strict response deadline",
    );
  const validityWindow = (limits?: SDKDa.DaAvailabilityValidityLimits) =>
    availabilityValidityWindow(lucid, `Availability ${action}`, limits);
  const queue = () =>
    required(snapshot.queue, "the authenticated queue header").utxo;
  const challengeRecord = () =>
    required(snapshot.record, "the authenticated challenge record");
  const terminal = () =>
    required(snapshot.terminal, "the terminal accumulator");
  if (action === "open") {
    const queueEntry = required(
      snapshot.queue,
      "the authenticated queue header",
    );
    const node = Data.castFrom(queueEntry.datum.data, SDK.StateQueueNode);
    if (node.availability_challenge !== null)
      throw new Error(
        "Availability open requires an unchallenged committed queue node",
      );
    const { daChallengeWindowMs, fetchTransactionCbor, resolveUnitMintTx } =
      context;
    // The validator requires the inclusive upper bound, validTo - 1, to fall
    // before the window's end.
    const { validFrom, validTo } = await validityWindow({
      upperLimitMs: node.block_time + daChallengeWindowMs,
    });
    const mintTx =
      resolveUnitMintTx !== undefined
        ? await resolveUnitMintTx({
            policyId: deployment.contracts.stateQueue.policyId,
            assetName: `${SDK.STATE_QUEUE_NODE_ASSET_NAME_PREFIX}${options.headerHash}`,
          })
        : undefined;
    const commitment = await recoverAvailabilityOpenCommitment({
      commitTxHash: mintTx?.txHash ?? queueEntry.utxo.txHash,
      daVerifierScriptHash: required(
        context.daVerifierScriptHash,
        "the deployment's DA verifier withdrawal script hash",
      ),
      fetchTransactionCbor:
        mintTx !== undefined ? async () => mintTx.cbor : fetchTransactionCbor,
      headerHash: options.headerHash,
      commitmentHash: node.da_commitment,
    });
    return Effect.runPromise(
      SDKDa.buildOpenDaAvailabilityChallengeTxProgram(lucid, deployment, {
        collateralInputs: [collateral],
        feeLovelace,
        validFrom,
        validTo,
        commitment,
        queue: queue(),
        challengerFunding: await liveOutRef(
          lucid,
          options.fundingOutRef,
          "--funding-out-ref",
        ),
        challenger: actor,
        daChallengeWindowMs,
      }),
    );
  }
  // Settling an expired tranche, and the timeout with the lock it takes,
  // need a lower bound past the response deadline; a publication's inclusive
  // upper bound must not pass it.
  const { validFrom, validTo } = await validityWindow(
    record === undefined
      ? {}
      : action === "timeout" || expiredSettlement
        ? { lowerLimitMs: record.response_deadline + 1n }
        : action === "publish"
          ? { upperLimitMs: record.response_deadline + 1n }
          : {},
  );
  const resources = {
    collateralInputs: [collateral],
    feeLovelace,
    validFrom,
    validTo,
  };
  if (action === "publish") {
    const active = required(record, "an opened challenge record");
    const path = required(
      options.payloadFile,
      "--payload-file with the exact retained envelope bytes",
    );
    if (
      BigInt((await stat(path)).size) !== active.commitment.payload_byte_length
    )
      throw new Error(
        "Availability payload file length differs from the frozen commitment",
      );
    const payload = await readFile(path);
    const plans = SDKDa.planDaAvailabilityPublications({
      commitment: active.commitment,
      payload,
      challengeAssetName: active.challenge_asset_name,
    });
    const tranche = required(
      snapshot.tranches.find(
        ({ datum }) =>
          "Active" in datum &&
          (options.trancheIndex === undefined ||
            datum.Active.descriptor.tranche_index ===
              BigInt(options.trancheIndex)),
      ),
      "an active requested tranche",
    );
    if (!("Active" in tranche.datum))
      throw new Error("Availability response tranche is already terminal");
    const thread = tranche.datum.Active;
    const publication = required(
      plans
        .find(
          (plan) =>
            plan.descriptor.tranche_index === thread.descriptor.tranche_index,
        )
        ?.publications.find((item) => item.chunk_offset === thread.next_offset),
      "the next committed chunk",
    );
    return Effect.runPromise(
      SDKDa.buildPublishDaAvailabilityChunkTxProgram(lucid, deployment, {
        ...resources,
        thread: tranche.utxo,
        previousCarrier: tranche.carrier,
        publication,
      }),
    );
  }
  if (action === "settle") {
    const tranche = required(
      snapshot.tranches.find(
        ({ datum }) =>
          ("Active" in datum ? datum.Active : datum.Receipt).descriptor
            .tranche_index === snapshot.terminalDatum?.next_tranche_index,
      ),
      "the next unsettled tranche",
    );
    return Effect.runPromise(
      SDKDa.buildSettleDaAvailabilityTrancheTxProgram(lucid, deployment, {
        ...resources,
        record: challengeRecord(),
        terminal: terminal(),
        thread: tranche.utxo,
        carrier: tranche.carrier,
      }),
    );
  }
  if (action === "close")
    return Effect.runPromise(
      SDKDa.buildCloseDaAvailabilityChallengeTxProgram(lucid, deployment, {
        ...resources,
        record: challengeRecord(),
        terminal: terminal(),
        queue: queue(),
      }),
    );
  const lock = snapshot.correctionLock.datum
    ? Data.from(snapshot.correctionLock.datum, SDK.CorrectionLockDatum)
    : undefined;
  const lockChallenge =
    typeof lock === "object" &&
    lock &&
    "Locked" in lock &&
    typeof lock.Locked.correction_identity === "object" &&
    "AvailabilityChallenge" in lock.Locked.correction_identity
      ? lock.Locked.correction_identity.AvailabilityChallenge
          .challenge_asset_name
      : undefined;
  const removal = {
    collateralInputs: resources.collateralInputs,
    validFrom,
    validTo,
    queue: queue(),
    predecessor: snapshot.predecessor?.utxo ?? snapshot.confirmedState.utxo,
    descendant: snapshot.descendant?.utxo,
    correctionLock: snapshot.correctionLock,
    challengeAssetName: required(
      record?.challenge_asset_name ?? lockChallenge,
      "the authenticated removal challenge identity",
    ),
    headerHash: options.headerHash,
  };
  if (action === "timeout")
    // Exact fee, paid by the pool's slash and the challenger reserve: no
    // wallet input and no change output. The wallet backs collateral only.
    return Effect.runPromise(
      SDKDa.buildTimeoutDaAvailabilityChallengeTxProgram(lucid, deployment, {
        ...removal,
        rentRefundAddress: availabilityTimeoutRentRefundAddress(
          required(lucid.config().network, "the Lucid network"),
          actor,
        ),
        fundingQueueTailRefInput: liveQueue?.at(-1)?.utxo,
        record: challengeRecord(),
        terminal: terminal(),
        pool: required(snapshot.pool, "the authenticated DA bond pool"),
      }),
    );
  const followUp = {
    ...removal,
    feeLovelace,
    rentRefundAddress: await lucid.wallet().address(),
    feeFunding: options.fundingOutRef
      ? await liveOutRef(lucid, options.fundingOutRef, "--funding-out-ref")
      : undefined,
  };
  if (action === "prune")
    return Effect.runPromise(
      SDKDa.buildPruneDaUnavailableBlockDescendantTxProgram(
        lucid,
        deployment,
        followUp,
      ),
    );
  return Effect.runPromise(
    SDKDa.buildRemoveDaUnavailableBlockTxProgram(lucid, deployment, followUp),
  );
};
