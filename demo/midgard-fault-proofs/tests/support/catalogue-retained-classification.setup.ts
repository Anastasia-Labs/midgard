/**
 * The installed-catalogue classifier over retained fixture payloads, shared by
 * the catalogue classification tests.
 */
import { NAMED_NETWORK_L1_SLOT_CONFIGS } from "@al-ft/midgard-core/l1-slot-config";
import type { LucidEvolution } from "@lucid-evolution/lucid";

import type { RetainedDaPayloadSource } from "../../src/transition-trace/fetch.js";
import {
  createTransitionTraceEventAuthority,
  requireTransitionTraceL1Events,
} from "../../src/transition-trace/l1-events.js";
import { createCatalogueCompleteCanonicalReplay } from "../../src/workflow/catalogue-replay.js";
import type { CompleteCanonicalReplayIsolation } from "../../src/workflow/complete-replay.create-complete-canonical-replay-union.js";
import { releaseFinalityAuthorityFromDeploymentBinding } from "../../src/workflow/deployment-manifest-binding.assert-deployment-info-matches-manifest.js";
import { authenticatedStateQueueObservationDigest } from "../../src/workflow/header-classifier.authenticated-state-queue-observation-digest.js";
import { createHeaderClassifier } from "../../src/workflow/header-classifier.create-header-classifier.js";
import { authenticatedHeaderObservation } from "../helpers/canonical-block-evidence-fixture.js";
import { TRANSITION_HISTORY_FIXTURE_PARAMETERS } from "../helpers/transition-history-fixture.js";
import { fixtureLedgerAt } from "./fixture-ledger.js";
import { fraudProofL1SourceForTest } from "./fraud-proof-l1-source.js";
import type { buildRetainedPlutusIdentityFixture } from "./retained-reason-classifier.build-retained-plutus-fixture.js";
import { captureRetainedPlutusIdentityOrigins } from "./retained-reason-classifier.capture-retained-plutus-identity-origins.js";
import { captureInput } from "./transition-l1-snapshot.js";

/** The raw L1 snapshot authority the current case installed; reset after each. */
export const transport = { raw: undefined as unknown };

const DEPLOYMENT = "d1".repeat(28);

export const setup = async (
  fixture: Parameters<typeof captureRetainedPlutusIdentityOrigins>[0] &
    Pick<
      Awaited<ReturnType<typeof buildRetainedPlutusIdentityFixture>>,
      "predecessor"
    >,
  sourceKind: "normal" | "forced",
  isolation?: CompleteCanonicalReplayIsolation,
) => {
  const seedHandle = await captureRetainedPlutusIdentityOrigins(fixture, {
    hubPolicy: DEPLOYMENT,
    omitEvent: sourceKind === "normal",
  });
  const {
    snapshot: seed,
    hub,
    events,
  } = requireTransitionTraceL1Events(seedHandle);
  const { binding: transitionBinding, authority } = captureInput(seed);
  const { policy } = transitionBinding.releaseFinality;
  const releaseFinalityAuthority =
    releaseFinalityAuthorityFromDeploymentBinding(transitionBinding);
  transport.raw = authority;
  const transitionTraceEventAuthority = createTransitionTraceEventAuthority({
    binding: transitionBinding,
    l1: fraudProofL1SourceForTest({ authority: () => transport.raw }),
  });
  // The fabricated-event authorities independently open the same L1 outputs.
  const lucid = {
    utxosAtWithUnit: async (address: string, unit: string) => {
      if (!fixture.historyOrders)
        throw new Error("Unexpected event lookup in transaction-only fixture");
      return hub.address === address && hub.assets[unit] === 1n ? [hub] : [];
    },
    utxosAt: async (address: string) =>
      events.flatMap(({ utxo }) => (utxo.address === address ? [utxo] : [])),
  } as unknown as LucidEvolution;
  const { retentionAddresses, ...limits } =
    TRANSITION_HISTORY_FIXTURE_PARAMETERS;
  const replayer = createCatalogueCompleteCanonicalReplay({
    history: {
      deposit: { ...limits, retentionAddress: retentionAddresses.deposit },
      withdrawal: {
        ...limits,
        retentionAddress: retentionAddresses.withdrawal,
      },
    },
    l1SlotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
    lucid,
    network: "Preprod",
    hubOraclePolicyId: transitionBinding.resolvedContracts.hubOraclePolicyId,
    minimumConfirmationDepth: policy.confirmationDepth,
    owner: "b1".repeat(28),
    ...(isolation === undefined ? {} : { isolation }),
  });
  const classifierInput = {
    l1SlotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
    hubOraclePolicyId: DEPLOYMENT,
    replayer,
    releaseFinalityAuthority,
    transitionTraceEventAuthority,
  };
  const classifier = await createHeaderClassifier(classifierInput);
  const sources: readonly RetainedDaPayloadSource[] = [
    {
      sourceId: "retained-fixture",
      fetchPayloadByHeaderHash: async (headerHash) => {
        const retained = [fixture.block, fixture.predecessor].find(
          (block) => block.headerHash === headerHash,
        );
        if (retained === undefined)
          throw new Error(
            "Retained catalogue fixture requested another header",
          );
        return {
          ok: true,
          sourceId: "retained-fixture",
          sourcePeerId: "unit",
          attempts: [],
          payloadEnvelopeCbor: retained.payloadEnvelopeCbor,
          provenance: {
            trustClass: "public_or_permissionless_da",
            sourceId: "retained-fixture/unit",
            grade: "security",
          },
        };
      },
    },
  ];
  const observation = authenticatedHeaderObservation(fixture.block);
  const classifyInput = {
    classifier,
    observation,
    sources,
    predecessorLedgerAt: fixtureLedgerAt(sources, [
      fixture.block,
      fixture.predecessor,
    ]),
    authenticatedObservationDigest:
      await authenticatedStateQueueObservationDigest({
        observation,
        minimumConfirmationDepth: policy.confirmationDepth,
      }),
  };
  return { replayer, classifierInput, classifyInput, transitionBinding };
};

// These cases construct retained evidence and replay the complete catalogue.
// The five-second unit budget timed out in 3/20 runs under concurrent load.
export const replayBudget = { timeout: 30_000 };
