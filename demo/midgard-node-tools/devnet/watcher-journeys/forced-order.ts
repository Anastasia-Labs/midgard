import { existsSync } from "node:fs";
import { join } from "node:path";

import {
  decodeMidgardForcedTxCanonical,
  decodeMidgardNativeByteListPreimage,
  decodeMidgardNativeTxFullFromCanonicalCbor,
  encodeMidgardForcedTxCanonical,
  submittedForcedTransactionFromNative,
} from "@al-ft/midgard-core";
import { deploymentManifestHubOraclePolicyId } from "@al-ft/midgard-core/deployment-manifest-identity";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKUsers from "@al-ft/midgard-sdk/users";
import { CML } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { readJourneyArtifact, writeJourneyArtifact } from "./artifacts.js";
import type { JourneyCategory } from "./fixture.js";
import { reconcileSignedCommit } from "./signed-commit-reconciliation.js";
import { createPreparedJourneyFixture } from "./staging.create-transaction-journey-fixture.js";
import {
  type JourneyFaultBuildInput,
  type JourneyFaultPreparationInput,
  type JourneyPreparedFault,
} from "./staging.decode-journey-retained-block.js";

type ForcedOrderCheckpoint = {
  hubOraclePolicyId: string;
  submittedTxCbor: string;
  signedCbor: string;
  txHash: string;
  metadata: SDKUsers.TxOrderBuildMetadata;
  confirmed: boolean;
};

const FORCED_ORDER = "forced-order.json";

/**
 * The L2 outputs (hex references) the forced order a family published in
 * `directory` spends; none for a family that published none.
 */
export const journeyForcedOrderSpends = async (
  directory: string,
): Promise<readonly string[]> => {
  const path = join(directory, FORCED_ORDER);
  if (!existsSync(path)) return [];
  const { submittedTxCbor } =
    await readJourneyArtifact<ForcedOrderCheckpoint>(path);
  return decodeMidgardNativeByteListPreimage(
    decodeMidgardForcedTxCanonical(Buffer.from(submittedTxCbor, "hex")).body
      .spendInputsPreimageCbor,
  ).map((outRef) => outRef.toString("hex"));
};

/** Stage the actual order consumed by a forced-verdict fixture and its control. */
export const publishJourneyForcedOrder = async (
  input: JourneyFaultPreparationInput,
  submittedTxCbor: Buffer,
): Promise<SDK.OutputReference> => {
  const { context, directory, onStage } = input;
  const { deployment, provider } = context;
  const { operatorLucid: lucid, contracts } = deployment;
  const checkpointPath = join(directory, FORCED_ORDER);
  const buildAttempt = async (): Promise<ForcedOrderCheckpoint> => {
    // A fault's signed header already binds this order's identity. Only an
    // unsigned preparation can choose a new nonce after authenticated retirement.
    const stagedPath = join(directory, "staged.json");
    if (existsSync(stagedPath)) {
      const staged = await readJourneyArtifact<{
        hubOraclePolicyId: string;
        signedCommit?: unknown;
        commitTxHash?: unknown;
      }>(stagedPath);
      if (
        staged.hubOraclePolicyId !==
          deploymentManifestHubOraclePolicyId(deployment.manifest) ||
        staged.signedCommit !== undefined ||
        staged.commitTxHash !== undefined
      )
        throw new Error(
          "Cannot replace a forced order bound by a signed or published fault commitment",
        );
    }
    await input.beforeUserEvent();
    const nonceInput = (await lucid.wallet().getUtxos()).find(
      (utxo) =>
        utxo.datum == null &&
        utxo.datumHash == null &&
        utxo.scriptRef == null &&
        Object.keys(utxo.assets).every((unit) => unit === "lovelace"),
    );
    if (nonceInput === undefined)
      throw new Error("No ordinary funding input for forced order");
    const mintingReference = deployment.references.get("txOrderMint");
    const refundAddress: SDKUsers.TxOrderRefundAddress =
      await Effect.runPromise(
        SDK.addressDataFromBech32(await lucid.wallet().address()),
      );
    const order = await Effect.runPromise(
      SDKUsers.buildUnsignedTxOrderTxWithMetadataProgram(lucid, contracts, {
        submittedTxCbor: submittedTxCbor.toString("hex"),
        nonceInput,
        refundAddress,
        // Tx-order references are optional in the deployment catalogue. The
        // SDK otherwise attaches this deployment's exact minting policy.
        ...(mintingReference === undefined
          ? {}
          : { referenceScripts: { txOrderMinting: mintingReference } }),
      }),
    );
    const signed = await order.tx.sign.withWallet().complete();
    const checkpoint: ForcedOrderCheckpoint = {
      hubOraclePolicyId: deploymentManifestHubOraclePolicyId(
        deployment.manifest,
      ),
      submittedTxCbor: submittedTxCbor.toString("hex"),
      signedCbor: signed.toCBOR(),
      txHash: signed.toHash(),
      metadata: order.metadata,
      confirmed: false,
    };
    const transaction = CML.Transaction.from_cbor_hex(checkpoint.signedCbor);
    try {
      if (
        !transaction.is_valid() ||
        CML.hash_transaction(transaction.body()).to_hex() !==
          checkpoint.txHash ||
        transaction.to_cbor_hex() !== checkpoint.signedCbor
      )
        throw new Error(
          "Built forced-order bytes changed their transaction identity",
        );
    } finally {
      transaction.free();
    }
    // Submit freshly built bytes immediately: their validity interval is short.
    // Every retry/restart first reconciles the durable exact attempt below.
    await writeJourneyArtifact(checkpointPath, checkpoint);
    onStage("forced order publication");
    let accepted: string | undefined;
    try {
      accepted = await provider.submitTx(checkpoint.signedCbor);
    } catch (cause) {
      onStage(
        `Forced order ${checkpoint.txHash} submission unresolved: ${String(cause)}`,
      );
    }
    if (accepted !== undefined && accepted !== checkpoint.txHash)
      throw new Error(
        "Provider changed the signed forced-order transaction hash",
      );
    return checkpoint;
  };
  let checkpoint = existsSync(checkpointPath)
    ? await readJourneyArtifact<ForcedOrderCheckpoint>(checkpointPath)
    : await buildAttempt();
  if (
    checkpoint.hubOraclePolicyId !==
      deploymentManifestHubOraclePolicyId(deployment.manifest) ||
    checkpoint.submittedTxCbor !== submittedTxCbor.toString("hex")
  )
    throw new Error(
      "Forced order checkpoint changed deployment or exact submitted transaction bytes",
    );
  for (;;) {
    // Even a prior confirmed checkpoint must survive current canonical
    // reobservation. Pending or unknown attempts retain their exact signed bytes.
    const disposition = await reconcileSignedCommit({
      attempt: { txHash: checkpoint.txHash, signedCbor: checkpoint.signedCbor },
      readRecovery: input.readSignedCommitRecovery,
      pollDelay: async () => {
        await deployment.chain.delaySlots(1);
      },
      resubmit: async (signedCbor) => {
        onStage("forced order publication");
        return provider.submitTx(signedCbor);
      },
      onStage,
    });
    if (disposition.kind === "included") {
      checkpoint.confirmed = true;
      await writeJourneyArtifact(checkpointPath, checkpoint);
      break;
    }
    onStage(
      `Forced order ${checkpoint.txHash} retired: ${disposition.reason}; rebuilding from current wallet state`,
    );
    checkpoint = await buildAttempt();
  }
  onStage("forced order inclusion interval");
  await deployment.chain.awaitLedgerTime(checkpoint.metadata.inclusionTime);
  if (
    input.predecessor.header.endTime >=
    BigInt(checkpoint.metadata.inclusionTime)
  )
    throw new Error("Forced order is not due after the retained predecessor");
  return checkpoint.metadata.txOrderId;
};

/** The submitted bytes a forced-order fixture places in its L1 order. */
export const journeyForcedOrderSubmission = (transaction: {
  canonicalCbor: Buffer;
}): Buffer =>
  encodeMidgardForcedTxCanonical(
    submittedForcedTransactionFromNative(
      decodeMidgardNativeTxFullFromCanonicalCbor(transaction.canonicalCbor),
    ),
  );

export const createForcedTransactionJourneyFixture = (
  category: JourneyCategory,
  prepareMaterial: (input: JourneyFaultPreparationInput) => {
    transaction: { canonicalCbor: Buffer };
  },
  builders: {
    buildFault(
      input: JourneyFaultBuildInput & { orderKey: SDK.OutputReference },
    ): ReturnType<JourneyPreparedFault["buildFault"]>;
    buildSuccessor(
      input: JourneyFaultBuildInput & { orderKey: SDK.OutputReference },
    ): ReturnType<JourneyPreparedFault["buildFault"]>;
  },
) =>
  createPreparedJourneyFixture(
    category,
    async (input) => {
      const material = prepareMaterial(input);
      const orderKey = await publishJourneyForcedOrder(
        input,
        journeyForcedOrderSubmission(material.transaction),
      );
      return {
        buildFault: (timed) => builders.buildFault({ ...timed, orderKey }),
        buildSuccessor: (timed) =>
          builders.buildSuccessor({ ...timed, orderKey }),
      };
    },
    { userEvents: 1 },
  );
