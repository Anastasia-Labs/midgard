/**
 * Reference publication sends every chained publication tx through the
 * node's one submit seam: the seam journals the exact signed
 * bytes as a `reference_publication` intent before the provider sees them,
 * and a journal refusal stops the publication with nothing sent.
 */
import "./helpers/follower-emulator-installed.js";

import * as SDK from "@al-ft/midgard-sdk/state-queue";
import {
  CML,
  Emulator,
  generateEmulatorAccount,
  Lucid,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";
import { expect, it } from "vitest";

import {
  IntentJournalRefused,
  type IntentJournalService,
  type RecordOutcome,
} from "../src/services/intent-journal.js";
import { readProviderWalletView } from "../src/services/intent-journal.wallet-view.js";
import { publishReferenceScripts } from "../src/transactions/reference-publication.publish-reference-scripts.js";
import { selectNodeWallet } from "../src/transactions/utils.wallet-view.js";
import { TEST_PLAN } from "./helpers/intent-journal.js";
import { nodeLedgerDouble } from "./helpers/node-ledger-double.js";

type Event =
  | Readonly<{ kind: "record"; family: string; cbor: string }>
  | Readonly<{ kind: "send"; cbor: string }>;

const scenario = async (refusePublication: boolean) => {
  const account = generateEmulatorAccount({ lovelace: 10_000_000_000n });
  const provider = new Emulator([account]);
  const lucid = await Lucid(provider, "Custom");
  selectNodeWallet(lucid, account.seedPhrase);
  const authPolicy = await SDK.createReferenceScriptAuthPolicy(lucid);
  const targets = Object.keys(SDK.REFERENCE_SCRIPT_AUTH_TOKEN_NAMES)
    .slice(0, 6)
    .map((name) => ({ name, script: authPolicy.mintingScript }));
  const events: Event[] = [];
  const submit = provider.submitTx.bind(provider);
  provider.submitTx = async (cbor) => {
    events.push({ kind: "send", cbor });
    return submit(cbor);
  };
  provider.awaitTx = async () => {
    provider.awaitBlock(1);
    return true;
  };
  const journal: IntentJournalService = {
    openPlan: Effect.succeed(TEST_PLAN),
    record: (intent, signedTxCbor, txHash, _purpose, gate) =>
      intent.kind === "journaled" &&
      intent.family === "reference_publication" &&
      refusePublication
        ? Effect.fail(
            new IntentJournalRefused({
              reason: "intent_input_untracked",
              txHash,
              message: `tx ${txHash} not submitted: refused`,
            }),
          )
        : Effect.sync((): RecordOutcome => {
            events.push({
              kind: "record",
              family: intent.kind === "journaled" ? intent.family : "none",
              cbor: signedTxCbor,
            });
            return { kind: "recorded" };
          }).pipe(
            Effect.zipLeft(
              gate === undefined ? Effect.void : gate(Effect.void),
            ),
          ),
    holds: () => [],
    handOff: () => [],
    adopt: () => undefined,
    refresh: () => Effect.void,
    // No follower here: the view is the provider's UTxOs, read afresh.
    walletView: readProviderWalletView,
    liveIntents: () => Effect.succeed([]),
  };
  const address = await lucid.wallet().address();
  const run = () =>
    publishReferenceScripts({
      lucid,
      address,
      targets,
      authPolicy,
      reserved: new Set(),
      journal,
      options: {
        mode: "serial",
        synchronize: async () => provider.slot,
        wait: async () => {
          provider.awaitBlock(1);
        },
      },
    });
  return { run, events, targets };
};

/** Whether `cbor` carries an authenticated reference-script output. */
const publishes = (cbor: string): boolean => {
  const outputs = CML.Transaction.from_cbor_hex(cbor).body().outputs();
  return Array.from(
    { length: outputs.len() },
    (_, i) => outputs.get(i).script_ref() !== undefined,
  ).some(Boolean);
};

it("journals each publication tx's exact bytes as a reference_publication intent before the provider sees them", async () => {
  const { run, events, targets } = await scenario(false);
  expect(await run()).toHaveLength(targets.length);
  const sends = events.flatMap((event, at) =>
    event.kind === "send" && publishes(event.cbor) ? [{ event, at }] : [],
  );
  expect(sends.length).toBeGreaterThan(0);
  for (const { event, at } of sends)
    expect(
      events
        .slice(0, at)
        .some(
          (prior) =>
            prior.kind === "record" &&
            prior.family === "reference_publication" &&
            prior.cbor === event.cbor,
        ),
    ).toBe(true);
});

it("sends no publication tx the journal refuses, and stops with the refusal", async () => {
  const { run, events } = await scenario(true);
  await expect(run()).rejects.toBeInstanceOf(IntentJournalRefused);
  expect(
    events.some((event) => event.kind === "send" && publishes(event.cbor)),
  ).toBe(false);
});

it("refreshes the wallet view after restart reconciliation when live journal holds prevent a cold-start skip", async () => {
  const account = generateEmulatorAccount({ lovelace: 10_000_000_000n });
  const emulator = new Emulator([account]);
  const node = nodeLedgerDouble(emulator);
  const lucid = await node.lucid([account.address]);
  selectNodeWallet(lucid, account.seedPhrase);
  const authPolicy = await SDK.createReferenceScriptAuthPolicy(lucid);
  const targets = Object.keys(SDK.REFERENCE_SCRIPT_AUTH_TOKEN_NAMES)
    .slice(0, 4)
    .map((name) => ({ name, script: authPolicy.mintingScript }));
  let waitCalls = 0;
  let walletViewReads = 0;
  const journal: IntentJournalService = {
    openPlan: Effect.succeed(TEST_PLAN),
    record: (_intent, _signedTxCbor, _txHash, _purpose, gate) =>
      Effect.succeed<RecordOutcome>({ kind: "recorded" }).pipe(
        Effect.zipLeft(gate === undefined ? Effect.void : gate(Effect.void)),
      ),
    holds: () => [],
    handOff: () => [],
    adopt: () => undefined,
    refresh: () => Effect.void,
    walletView: (l, addr) =>
      Effect.suspend(() => {
        walletViewReads += 1;
        // Before restart reconciliation advances the chain, a live intent holds
        // the wallet's only funding UTxO. Once reconciliation runs, the intent
        // has expired and the live provider UTxOs are available again.
        if (waitCalls === 0) {
          return Effect.succeed({
            address: addr,
            source: "follower" as const,
            utxos: [],
            held: new Set(["deadbeef".repeat(8) + "#0"]),
            predictedBy: new Map<string, string>(),
          });
        }
        return readProviderWalletView(l, addr);
      }),
    liveIntents: () => Effect.succeed([]),
  };
  const address = await lucid.wallet().address();
  const published = await publishReferenceScripts({
    lucid,
    address,
    targets,
    authPolicy,
    reserved: new Set(),
    journal,
    options: {
      mode: "serial",
      fastDevnet: true,
      synchronize: async () => emulator.slot,
      wait: async () => {
        waitCalls += 1;
        node.nextBlock();
      },
    },
  });
  expect(waitCalls).toBeGreaterThan(0);
  expect(walletViewReads).toBeGreaterThanOrEqual(2);
  expect(published).toHaveLength(targets.length);
});
