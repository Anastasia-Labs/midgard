import * as SDK from "@al-ft/midgard-sdk/state-queue";
import {
  Emulator,
  generateEmulatorAccount,
  Lucid,
  type LucidEvolution,
  type Provider,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";
import {
  IntentJournal,
  IntentJournalWithoutFollower,
} from "mg-sequencer/services/intent-journal";
import { publishReferenceScripts } from "mg-sequencer/transactions/reference-publication.publish-reference-scripts";
import {
  computeLaneSplitAmounts,
  configureReferencePublication,
  DEVNET_CHAINED_LANE_COUNT,
  packReferencePublicationBatches,
  referencePublicationFundingRequired,
  referencePublicationLaneFundingRequired,
} from "mg-sequencer/transactions/reference-publication.reference-publication-funding-required";
import { referencePublicationPlainBalanceRequired } from "mg-sequencer/transactions/reference-scripts.ensure-reference-script-targets-program";
import { describe, expect, it } from "vitest";

const wrapEmulatorAsCustomProvider = (
  emulator: Emulator,
  onSubmit?: (cbor: string) => Promise<string>,
): Provider => ({
  getProtocolParameters: () => emulator.getProtocolParameters(),
  getUtxos: (addressOrCredential) => emulator.getUtxos(addressOrCredential),
  getUtxosWithUnit: (addressOrCredential, unit) =>
    emulator.getUtxosWithUnit(addressOrCredential, unit),
  getUtxoByUnit: (unit) => emulator.getUtxoByUnit(unit),
  getUtxosByOutRef: (outRefs) => emulator.getUtxosByOutRef(outRefs),
  getDelegation: (rewardAddress) => emulator.getDelegation(rewardAddress),
  getDatum: (datumHash) => emulator.getDatum(datumHash),
  getTransactionStatus: (txHash) => emulator.getTransactionStatus(txHash),
  awaitTx: async () => {
    emulator.awaitBlock(1);
    return true;
  },
  evaluateTx: (tx, additionalUTxOs) => emulator.evaluateTx(tx, additionalUTxOs),
  submitTx: (tx) => (onSubmit ? onSubmit(tx) : emulator.submitTx(tx)),
});

const createCustomDevnetFixture = async (input?: {
  readonly lovelace?: bigint;
  readonly onSubmit?: (cbor: string, emulator: Emulator) => Promise<string>;
}) => {
  const account = generateEmulatorAccount({
    lovelace: input?.lovelace ?? 50_000_000_000n,
  });
  const emulator = new Emulator([account]);
  const emulatorLucid = await Lucid(emulator, "Custom");
  const provider = wrapEmulatorAsCustomProvider(emulator, (cbor) =>
    input?.onSubmit ? input.onSubmit(cbor, emulator) : emulator.submitTx(cbor),
  );
  const lucid = await Lucid(provider, "Custom", {
    slotConfig: { zeroTime: emulator.time, zeroSlot: 0, slotLength: 1_000 },
  });
  lucid.selectWallet.fromSeed(account.seedPhrase);
  lucid.currentSlot = () => emulatorLucid.currentSlot();
  lucid.slotToUnixTime = (slot) => emulatorLucid.slotToUnixTime(slot);
  lucid.unixTimeToSlot = (unixTime) => emulatorLucid.unixTimeToSlot(unixTime);
  const authPolicy = await SDK.createReferenceScriptAuthPolicy(lucid);
  return { account, emulator, provider, lucid, authPolicy };
};

describe("Custom devnet reference-script publication hardening", () => {
  it("forbids cold-start restartBound skip on retry after any submission attempt under the same auth policy", async () => {
    let failSubmits = true;
    const { emulator, lucid, authPolicy } = await createCustomDevnetFixture({
      onSubmit: async (cbor, inner) => {
        if (failSubmits) {
          throw new Error("simulated transient submit transport error");
        }
        const txHash = await inner.submitTx(cbor);
        inner.awaitBlock(1);
        return txHash;
      },
    });
    const address = await lucid.wallet().address();
    const targets = Object.keys(SDK.REFERENCE_SCRIPT_AUTH_TOKEN_NAMES)
      .slice(0, 4)
      .map((name) => ({ name, script: authPolicy.mintingScript }));
    const journal = Effect.runSync(
      Effect.provide(IntentJournal, IntentJournalWithoutFollower),
    );
    let waitCalls = 0;
    const options = {
      mode: "chained" as const,
      fastDevnet: true,
      coldStart: true,
      synchronize: async () => emulator.slot,
      wait: async () => {
        waitCalls += 1;
        emulator.awaitBlock(1);
      },
    };

    const startSlot = emulator.slot;
    await expect(
      publishReferenceScripts({
        lucid,
        address,
        targets,
        authPolicy,
        reserved: new Set(),
        options,
        journal,
      }),
    ).rejects.toThrow(/simulated transient submit transport error/u);
    // Attempt 1 skipped the 300s restartBound wait before trying to submit.
    expect(waitCalls).toBe(0);
    expect(emulator.slot).toBe(startSlot);

    // Retry on the same (lucid, authPolicy) while canonical refs are still 0:
    // must NOT skip restartBound now that a submission was already attempted.
    failSubmits = false;
    const slotBeforeRetry = emulator.slot;
    const expectedRestartBound = lucid.unixTimeToSlot(
      lucid.slotToUnixTime(lucid.currentSlot()) +
        SDK.REFERENCE_SCRIPT_PUBLICATION_VALIDITY_MS,
    );
    const resolved = await publishReferenceScripts({
      lucid,
      address,
      targets,
      authPolicy,
      reserved: new Set(),
      options,
      journal,
    });
    expect(resolved).toHaveLength(targets.length);
    expect(waitCalls).toBeGreaterThan(0);
    expect(emulator.slot).toBeGreaterThanOrEqual(expectedRestartBound);
    expect(emulator.slot).toBeGreaterThan(slotBeforeRetry + 200);
  });

  it("budgets all 8 chained lane overheads on Custom devnet while keeping Preprod at 2-lane baseline", async () => {
    const { lucid, authPolicy } = await createCustomDevnetFixture();
    const address = await lucid.wallet().address();
    configureReferencePublication(lucid, {
      mode: "chained",
      fastDevnet: true,
      synchronize: async () => 0,
    });
    // 64 small scripts pack into 8 batches (DEVNET_MAX_TARGETS_PER_BATCH = 8) -> 8 lanes.
    const targets = Object.keys(SDK.REFERENCE_SCRIPT_AUTH_TOKEN_NAMES)
      .slice(0, 64)
      .map((name) => ({ name, script: authPolicy.mintingScript }));
    const batches = packReferencePublicationBatches(targets, true);
    expect(batches.length).toBeGreaterThanOrEqual(DEVNET_CHAINED_LANE_COUNT);

    const laneCount = DEVNET_CHAINED_LANE_COUNT;
    const laneRequirements = Array.from({ length: laneCount }, (_, lane) =>
      referencePublicationLaneFundingRequired(
        lucid,
        address,
        batches.filter((_, i) => i % laneCount === lane).flat(),
        authPolicy,
      ),
    );
    const plainBudget = referencePublicationPlainBalanceRequired(
      lucid,
      address,
      targets,
      authPolicy,
      "chained",
    ).publication;

    // A wallet funded to the exact preflight budget must satisfy computeLaneSplitAmounts across 8 lanes.
    expect(() =>
      computeLaneSplitAmounts([plainBudget], laneRequirements),
    ).not.toThrow();
    expect(() =>
      computeLaneSplitAmounts([plainBudget - 1n], laneRequirements),
    ).toThrow(/Insufficient plain wallet funding for 8 publication lanes/u);

    // Preprod (non-Custom) must remain on the conservative 2-lane baseline.
    const preprodLucid = {
      config: () => ({
        ...lucid.config(),
        network: "Preprod",
      }),
    } as unknown as LucidEvolution;
    const preprodFunding = referencePublicationFundingRequired(
      preprodLucid,
      address,
      targets,
      authPolicy,
    );
    const singleLaneBaseline = referencePublicationLaneFundingRequired(
      lucid,
      address,
      targets,
      authPolicy,
    );
    expect(preprodFunding).toBe(singleLaneBaseline);
    expect(
      referencePublicationFundingRequired(lucid, address, targets, authPolicy),
    ).toBe(
      singleLaneBaseline +
        6n *
          (SDK.SCRIPT_REF_PUBLICATION_FUNDING_BUFFER_LOVELACE +
            SDK.SCRIPT_REF_OUTPUT_LOVELACE),
    );
  });
});
