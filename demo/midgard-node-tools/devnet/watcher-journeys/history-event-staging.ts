import { existsSync } from "node:fs";
import { join } from "node:path";

import { deploymentManifestHubOraclePolicyId } from "@al-ft/midgard-core/deployment-manifest-identity";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKUsers from "@al-ft/midgard-sdk/users";
import {
  CML,
  coreToTxOutput,
  credentialToAddress,
  Data,
  type LucidEvolution,
  type TxSignBuilder,
  type UTxO,
  walletFromSeed,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";
import {
  buildPastProtectedPredecessor,
  ledgerClock,
} from "mg-challenger/tests/support/history-predecessor-hold";
import type { publishWorkflowDeploymentOnChain } from "mg-sequencer/tests/helpers/published-workflow-deployment";

import { readJourneyArtifact, writeJourneyArtifact } from "./artifacts.js";
import type { StagedHistoryEvent } from "./history-events.retain-journey-withdrawals.js";
import { journeyNetwork } from "./journey-network.js";
import type { JourneyFaultPreparationInput } from "./staging.decode-journey-retained-block.js";

type EventMetadata = {
  address: string;
  unit: string;
  inclusionTime: number;
  validTo: number;
};
type HistoryEventCheckpoint = {
  hubOraclePolicyId: string;
  request: string;
  signedCbor: string;
  txHash: string;
  metadata: EventMetadata;
  outcome: "prepared" | "submitted" | "confirmed" | "unknown";
  event?: UTxO;
};

/** Read the full authenticated list, including actual retained payload bytes. */
export const readJourneyHistoryEvent = async (
  lucid: LucidEvolution,
  contracts: SDK.MidgardValidators,
  unit: string,
): Promise<StagedHistoryEvent> => {
  const pair = SDKUsers.requireEventHistoryContracts(contracts);
  const policyId = unit.slice(0, 56);
  const orders =
    policyId === pair.deposit.list.policyId
      ? await Effect.runPromise(
          SDKUsers.fetchDepositUTxOsProgram(
            lucid,
            SDKUsers.eventHistoryDeploymentFromContracts(pair.deposit),
          ),
        )
      : policyId === pair.withdrawal.list.policyId
        ? await Effect.runPromise(
            SDKUsers.fetchWithdrawalUTxOsProgram(
              lucid,
              SDKUsers.eventHistoryDeploymentFromContracts(pair.withdrawal),
            ),
          )
        : undefined;
  if (orders === undefined)
    throw new Error("Journey history policy differs from the deployment");
  const matches = orders.filter((order) => order.assetName === unit.slice(56));
  if (matches.length !== 1)
    throw new Error("Journey event is absent from its authenticated history");
  return { order: matches[0]!, policyId };
};

const assertRecordedHistoryFacts = (
  event: StagedHistoryEvent,
  signedCbor: string,
  unit: string,
) => {
  const outputs = CML.Transaction.from_cbor_hex(signedCbor).body().outputs();
  const matches: UTxO[] = [];
  for (let index = 0; index < outputs.len(); index++) {
    const output = coreToTxOutput(outputs.get(index));
    if (
      output.address === event.order.utxo.address &&
      output.assets[unit] === 1n
    )
      matches.push({ ...output, txHash: "00".repeat(32), outputIndex: index });
  }
  const expected = matches[0];
  if (matches.length !== 1 || expected?.datum == null)
    throw new Error("Recorded transaction lacks a unique history Order");
  const node = Data.from(expected.datum, SDKUsers.EventHistoryNode);
  if (
    node.payload === "RootContent" ||
    !("Order" in node.payload) ||
    Data.to(node.payload.Order.facts, SDKUsers.EventHistoryFacts) !==
      Data.to(event.order.facts, SDKUsers.EventHistoryFacts) ||
    !SDKUsers.assetsEqual(
      SDKUsers.eventHistoryOriginalAssets(
        node,
        expected.assets,
        event.policyId,
      ),
      event.order.originalAssets,
    )
  )
    throw new Error(
      "Current history differs from the recorded immutable event and funds",
    );
};

/** Only ordinary funding is spent by an event publication. */
export const isOrdinaryFunding = (utxo: UTxO) =>
  utxo.datum == null &&
  utxo.datumHash == null &&
  utxo.scriptRef == null &&
  Object.keys(utxo.assets).every((unit) => unit === "lovelace");

/**
 * Submit one recorded SDK-built event and await its confirmation. Restart
 * reconciles its canonical output and resubmits only the original bytes.
 * Unknown outcomes never allocate a new nonce. The common runner serializes
 * this with all other wallet spending.
 */
const confirmEvent = async (
  input: JourneyFaultPreparationInput,
  request: JourneyEventPublicationRequest,
): Promise<HistoryEventCheckpoint> => {
  const { context, directory, onStage } = input;
  const { deployment, provider } = context;
  const lucid = deployment.operatorLucid;
  const path = join(directory, `${request.name}.json`);
  let checkpoint: HistoryEventCheckpoint;
  if (existsSync(path)) {
    checkpoint = await readJourneyArtifact<HistoryEventCheckpoint>(path);
    if (
      checkpoint.hubOraclePolicyId !==
        deploymentManifestHubOraclePolicyId(deployment.manifest) ||
      checkpoint.request !== request.identity
    )
      throw new Error(
        "Event checkpoint differs from the deployment or exact requested action",
      );
    const hash = CML.hash_transaction(
      CML.Transaction.from_cbor_hex(checkpoint.signedCbor).body(),
    ).to_hex();
    if (hash !== checkpoint.txHash)
      throw new Error(
        "Event checkpoint signed bytes differ from recorded hash",
      );
  } else {
    await input.beforeUserEvent();
    const funding = (
      await lucid.utxosAt(await lucid.wallet().address())
    ).filter(isOrdinaryFunding);
    if (funding.length === 0)
      throw new Error("No ordinary funding inputs for event publication");
    lucid.overrideUTxOs(funding);
    // On the ledger clock: a live tip trails the wall clock.
    const built = await buildPastProtectedPredecessor(
      () => request.build(),
      ledgerClock(deployment.chain),
    ).finally(() => lucid.clearUTxOOverride());
    const signed = await built.tx.sign.withWallet().complete();
    checkpoint = {
      hubOraclePolicyId: deploymentManifestHubOraclePolicyId(
        deployment.manifest,
      ),
      request: request.identity,
      signedCbor: signed.toCBOR(),
      txHash: signed.toHash(),
      metadata: built.metadata,
      outcome: "prepared",
    };
    await writeJourneyArtifact(path, checkpoint);
  }
  const eventOutputs = () =>
    provider.getUtxosWithUnit(
      checkpoint.metadata.address,
      checkpoint.metadata.unit,
    );
  let outputs = await eventOutputs();
  if (outputs.length > 1) throw new Error("Event role token is duplicated");
  if (outputs.length === 0) {
    if (checkpoint.outcome === "confirmed")
      throw new Error(
        "Confirmed event is unavailable; reconcile protocol consumption before resuming",
      );
    if (deployment.chain.now() >= checkpoint.metadata.validTo)
      throw new Error(
        `Recorded event ${checkpoint.txHash} expired without an available output; explicit reconciliation is required`,
      );
    onStage(`${request.name} publication`);
    checkpoint.outcome = "unknown";
    await writeJourneyArtifact(path, checkpoint);
    try {
      const hash = await provider.submitTx(checkpoint.signedCbor);
      if (hash !== checkpoint.txHash)
        throw new Error("Provider changed signed event transaction hash");
      checkpoint.outcome = "submitted";
      await writeJourneyArtifact(path, checkpoint);
    } catch (cause) {
      outputs = await eventOutputs();
      if (outputs.length !== 1)
        throw new Error(
          `Event ${checkpoint.txHash} submission needs reconciliation; exact signed record retained`,
          { cause },
        );
    }
    await provider.awaitTx(checkpoint.txHash, 500);
    outputs = await eventOutputs();
  }
  const event = outputs[0];
  if (outputs.length !== 1 || event === undefined)
    throw new Error("Confirmed event differs from the recorded transaction");
  checkpoint.outcome = "confirmed";
  checkpoint.event = event;
  await writeJourneyArtifact(path, checkpoint);
  return checkpoint;
};

/**
 * Publish the events one after another, then wait once, until the latest of
 * their inclusion times, and read each back as the history records it.
 */
const publishEvents = async (
  input: JourneyFaultPreparationInput,
  requests: readonly JourneyEventPublicationRequest[],
): Promise<StagedHistoryEvent[]> => {
  const { deployment } = input.context;
  const confirmed: HistoryEventCheckpoint[] = [];
  for (const request of requests)
    confirmed.push(await confirmEvent(input, request));
  input.onStage(
    `${requests.map(({ name }) => name).join(", ")} inclusion interval`,
  );
  await deployment.chain.awaitLedgerTime(
    Math.max(...confirmed.map(({ metadata }) => metadata.inclusionTime)),
  );
  const staged: StagedHistoryEvent[] = [];
  for (const checkpoint of confirmed) {
    if (
      BigInt(checkpoint.metadata.inclusionTime) <=
      input.predecessor.header.endTime
    )
      throw new Error("Event is not after the retained predecessor");
    const event = await readJourneyHistoryEvent(
      deployment.operatorLucid,
      deployment.contracts,
      checkpoint.metadata.unit,
    );
    assertRecordedHistoryFacts(
      event,
      checkpoint.signedCbor,
      checkpoint.metadata.unit,
    );
    staged.push(event);
  }
  return staged;
};

/** The retained ledger output owner, derived from its actual seed phrase. */
export const journeyLedgerOwnerKey = (seedPhrase: string) =>
  CML.PrivateKey.from_bech32(
    walletFromSeed(seedPhrase, { network: journeyNetwork().network })
      .paymentKey,
  );

export const ownerKey = (input: JourneyFaultPreparationInput) =>
  journeyLedgerOwnerKey(input.ledgerOwnerSeedPhrase);

/** Publication request shared by live staging and local event verification. */
export type JourneyEventPublicationRequest = {
  name: string;
  identity: string;
  build(): Promise<{ tx: TxSignBuilder; metadata: EventMetadata }>;
};

type EventDeployment = Pick<
  Awaited<ReturnType<typeof publishWorkflowDeploymentOnChain>>,
  "operatorLucid" | "contracts" | "references"
>;

/** The SDK withdrawal request the drill publishes for this owner and body. */
const journeyWithdrawalConfig = async (input: {
  deployment: EventDeployment;
  ownerKey: CML.PrivateKey;
  body: SDK.WithdrawalBody;
}): Promise<SDKUsers.SubmitWithdrawalConfig> => {
  const { deployment, body } = input;
  const key = input.ownerKey;
  if (key.to_public().hash().to_hex() !== body.l2_owner)
    throw new Error("Withdrawal signer does not own the retained output");
  const reference = deployment.references.get("withdrawalMint");
  if (reference === undefined)
    throw new Error("Missing published withdrawal minting reference");
  return {
    body,
    signature: SDK.signWithdrawalBody(key, body),
    refundAddress: await Effect.runPromise(
      SDK.addressDataFromBech32(
        await deployment.operatorLucid.wallet().address(),
      ),
    ),
    referenceScripts: { withdrawalMinting: reference },
  };
};

/**
 * What the SDK requires of a withdrawal of `body`, as the drill would
 * publish it: the lovelace its Order locks (`quoteUserHistoryFunding`, through
 * `prepareWithdrawalSubmissionProgram`), and the least lovelace the withdrawn
 * Value must hold for its payout output (`targetMinimum`). The SDK refuses a
 * withdrawal whose withdrawn lovelace is below either.
 */
export const journeyWithdrawalQuote =
  (input: { deployment: EventDeployment; ownerKey: CML.PrivateKey }) =>
  async (body: SDK.WithdrawalBody) => {
    const prepared = await Effect.runPromise(
      SDKUsers.prepareWithdrawalSubmissionProgram(
        input.deployment.operatorLucid,
        input.deployment.contracts,
        await journeyWithdrawalConfig({ ...input, body }),
      ),
    );
    const orderLovelace = prepared.request.assets.lovelace ?? 0n;
    return {
      orderLovelace,
      targetMinimum: SDKUsers.eventHistoryWithdrawalFunding(
        prepared.request.payloadCbor,
        orderLovelace,
      ).targetMinimum,
    };
  };

/** The exact withdrawal the SDK publishes for this owner, body and ordinal. */
export const journeyWithdrawalEventRequest = (input: {
  deployment: EventDeployment;
  ownerKey: CML.PrivateKey;
  body: SDK.WithdrawalBody;
  ordinal: number;
}): JourneyEventPublicationRequest => {
  const { deployment, body, ordinal } = input;
  return {
    name: `withdrawal-${ordinal}`,
    identity: SDK.withdrawalBodyBytes(body),
    build: async () => {
      const built = await Effect.runPromise(
        SDKUsers.buildUnsignedWithdrawalTxWithMetadataProgram(
          deployment.operatorLucid,
          deployment.contracts,
          await journeyWithdrawalConfig(input),
        ),
      );
      return {
        tx: built.tx,
        metadata: {
          address: built.metadata.withdrawalAddress,
          unit: built.metadata.withdrawalAuthUnit,
          inclusionTime: built.metadata.inclusionTime,
          validTo: built.metadata.validTo,
        },
      };
    },
  };
};

/** `count` withdrawals of one body, published together under one event wait. */
export const publishJourneyWithdrawals = (
  input: JourneyFaultPreparationInput,
  body: SDK.WithdrawalBody,
  count: number,
) =>
  publishEvents(
    input,
    Array.from({ length: count }, (_, ordinal) =>
      journeyWithdrawalEventRequest({
        deployment: input.context.deployment,
        ownerKey: ownerKey(input),
        body,
        ordinal,
      }),
    ),
  );

/**
 * The lovelace a family's deposit locks, paid from operator-2's wallet. The
 * attached drill's funding check allows each user event of a family this
 * much.
 */
export const JOURNEY_USER_EVENT_LOVELACE = 10_000_000n;

/** The exact ordinary deposit the SDK publishes for this owner credential. */
export const journeyDepositEventRequest = (input: {
  deployment: EventDeployment;
  ownerKey: CML.PrivateKey;
}): JourneyEventPublicationRequest => {
  const { deployment } = input;
  const address = credentialToAddress(journeyNetwork().network, {
    type: "Key",
    hash: input.ownerKey.to_public().hash().to_hex(),
  });
  return {
    name: "deposit",
    identity: `${address}/${JOURNEY_USER_EVENT_LOVELACE.toString()}/no-datum`,
    build: async () => {
      const reference = deployment.references.get("depositMint");
      if (reference === undefined)
        throw new Error("Missing published deposit minting reference");
      const built = await Effect.runPromise(
        SDKUsers.buildUnsignedDepositTxWithMetadataProgram(
          deployment.operatorLucid,
          deployment.contracts,
          {
            l2Address: address,
            l2Datum: null,
            lovelace: JOURNEY_USER_EVENT_LOVELACE,
            additionalAssets: {},
            referenceScripts: { depositMinting: reference },
          },
        ),
      );
      return {
        tx: built.tx,
        metadata: {
          address: built.metadata.depositAddress,
          unit: built.metadata.depositAuthUnit,
          inclusionTime: built.metadata.inclusionTime,
          validTo: built.metadata.validTo,
        },
      };
    },
  };
};

export const publishJourneyDeposit = async (
  input: JourneyFaultPreparationInput,
) => {
  const [deposit] = await publishEvents(input, [
    journeyDepositEventRequest({
      deployment: input.context.deployment,
      ownerKey: ownerKey(input),
    }),
  ]);
  return deposit!;
};
