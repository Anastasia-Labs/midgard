/**
 * Validation-trace defender Postgres + Emulator tests for `award` and
 * `resolution` holder expiry: `surveyValidationTraceDefense` (including
 * untracked `boundary -> prepare` out-ref confirmation and orphan threads),
 * `resolveExpiryHolderReference` (via `l1_outputs_script_ref`), and
 * `playExpiry` transaction building.
 */
import { MIDGARD_VALIDATION_DISPUTE_MAX_DURATION_MS } from "@al-ft/midgard-core";
import { DEPLOYMENT_MEMBERS } from "@al-ft/midgard-core/deployment-manifest-identity";
import { validationTraceThreadTokenName } from "@al-ft/midgard-fault-proofs/validation-trace-dispute/defender";
import {
  applyChainSyncEvent,
  type FactStore,
  openPostgresFactStore,
  type TrackedSet,
} from "@al-ft/midgard-l1-follower";
import {
  SIM_ORIGIN,
  SimChain,
  simUniverse,
} from "@al-ft/midgard-l1-follower/testing";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import type { SqlClient } from "@effect/sql";
import { PgClient } from "@effect/sql-pg";
import {
  Constr,
  credentialToAddress,
  credentialToRewardAddress,
  Data,
  Emulator,
  generateEmulatorAccount,
  getAddressDetails,
  Lucid,
  type UTxO,
} from "@lucid-evolution/lucid";
import { Effect, Redacted } from "effect";
import { afterAll, afterEach, describe, expect, it } from "vitest";

import * as Schema from "../src/database/schema.js";
import { NodeConfig } from "../src/services/config.js";
import { IntentJournal } from "../src/services/intent-journal.js";
import {
  resolveExpiryHolderReference,
  type ValidationTraceDefenseReferences,
} from "../src/validation-trace-defense/deployment.js";
import { validationTraceDefenseChain } from "../src/validation-trace-defense/discovery.js";
import { VALIDATION_TRACE_AWARD_ROLE } from "../src/validation-trace-defense/holders.js";
import { playExpiry } from "../src/validation-trace-defense/play.js";
import { surveyValidationTraceDefense } from "../src/validation-trace-defense/survey.js";
import { testDatabases } from "./helpers/l1-events-store.js";
import {
  buildSyntheticDispute,
  inspectExpiryTx,
  makeBoundaryThreadDatumHex,
  makeRecordingJournal,
  makeRefUtxo,
  makeStepDatumHex,
  makeSyntheticDefensePort,
  scriptAddrBytes,
  scriptRawBytes,
  singleAsset,
} from "./validation-trace-defense-expiry.fixture.js";

const databases = testDatabases();
const openedStores: FactStore[] = [];
afterEach(async () => {
  await Promise.all(openedStores.splice(0).map((s) => s.close()));
});
afterAll(async () => {
  await databases.dropAll();
});

describe("validation-trace defender expiry reference resolution and playExpiry", () => {
  it("confirms untracked resolution hops in survey, resolves holder refs via Postgres, and builds valid expiry txs for award and resolution", async () => {
    const { dispute, byContract } = buildSyntheticDispute();
    const chain = validationTraceDefenseChain(dispute);
    const prepare = byContract.get("validationTraceDisputeCekPrepare")!;
    const { award, case: caseScript, threadExpiry } = dispute;

    const funder = generateEmulatorAccount({ lovelace: 200_000_000n });
    const ourVkh = getAddressDetails(funder.address).paymentCredential!.hash;
    const pocketAddress = credentialToAddress("Custom", {
      type: "Key",
      hash: ourVkh,
    });
    const refWallet = generateEmulatorAccount({ lovelace: 200_000_000n });
    const emulator = new Emulator([funder, refWallet]);
    const caseConfigAddr = credentialToAddress("Custom", {
      type: "Script",
      hash: dispute.caseConfig.policyId,
    });
    const caseConfigUnit =
      dispute.caseConfig.policyId + SDKDa.VALIDATION_CASE_CONFIG_ASSET_NAME;
    const startedAt = BigInt(emulator.now());
    const expiryHeader: SDKDa.ThreadExpiryHeader = {
      started_at: startedAt,
      defender_vkh: ourVkh,
      thread_expiry_v1: threadExpiry.withdrawalScriptHash,
    };
    const awardCaseId = "aa".repeat(32);
    const resCaseId = "bb".repeat(32);
    const awardThreadUnit =
      caseScript.policyId + validationTraceThreadTokenName(awardCaseId, ourVkh);
    const resThreadUnit =
      caseScript.policyId + validationTraceThreadTokenName(resCaseId, ourVkh);
    const prover = "77".repeat(28);
    const awardDatumHex = makeStepDatumHex(
      prover,
      new Constr(0, [new Constr(0, [1n])]),
      expiryHeader,
    );
    const resDatumHex = makeStepDatumHex(
      prover,
      new Constr(1, []),
      expiryHeader,
    );
    const caseConfigDatumHex = Data.to(
      {
        source_v1: dispute.source.spendingScriptHash,
        game_v1: dispute.game.spendingScriptHash,
        boundary_v1: dispute.boundary.spendingScriptHash,
        award_v1: award.spendingScriptHash,
        timeout_v1: dispute.timeout.spendingScriptHash,
        dispute_bond_v1: dispute.disputeBond.spendingScriptHash,
        thread_expiry_v1: threadExpiry.withdrawalScriptHash,
      },
      SDKDa.CaseConfig,
    );

    const references: ValidationTraceDefenseReferences = {
      case: makeRefUtxo(0x10, 0, refWallet.address, caseScript.spendingScript),
      game: makeRefUtxo(
        0x10,
        1,
        refWallet.address,
        dispute.game.spendingScript,
      ),
      timeout: makeRefUtxo(
        0x10,
        2,
        refWallet.address,
        dispute.timeout.spendingScript,
      ),
      boundary: makeRefUtxo(
        0x10,
        3,
        refWallet.address,
        dispute.boundary.spendingScript,
      ),
      threadExpiry: makeRefUtxo(
        0x10,
        4,
        refWallet.address,
        threadExpiry.withdrawalScript,
      ),
    };
    const pocketUtxo: UTxO = {
      txHash: "13".repeat(32),
      outputIndex: 0,
      address: pocketAddress,
      assets: { lovelace: 10_000_000n },
    };

    const putLedger = (utxos: readonly UTxO[]) => {
      for (const utxo of utxos) {
        emulator.ledger[`${utxo.txHash}${utxo.outputIndex.toString()}`] = {
          utxo,
          spent: false,
        };
      }
    };
    putLedger([...Object.values(references), pocketUtxo]);

    const lucid = await Lucid(emulator, "Custom", {
      slotConfig: {
        zeroTime: emulator.now() - emulator.slot * 1000,
        zeroSlot: 0,
        slotLength: 1000,
      },
    });
    lucid.selectWallet.fromSeed(funder.seedPhrase);
    const regTx = await (
      await lucid
        .newTx()
        .registerStake(
          credentialToRewardAddress("Custom", {
            type: "Script",
            hash: threadExpiry.withdrawalScriptHash,
          }),
        )
        .complete()
    ).sign
      .withWallet()
      .complete();
    await lucid.awaitTx(await regTx.submit());
    lucid.selectWallet.fromSeed(funder.seedPhrase, {
      addressType: "Enterprise",
    });

    // Initialize node + follower Postgres DB; track core+award (NOT prepare)
    // to exercise untracked `boundary -> prepare` promotion in `survey`.
    const connectionString = await databases.create();
    const pgLayer = PgClient.layer({ url: Redacted.make(connectionString) });
    await Effect.runPromise(Schema.ensure.pipe(Effect.provide(pgLayer)));

    const refAddrBuf = Buffer.from(
      getAddressDetails(refWallet.address).address.hex,
      "hex",
    );
    const tracked: TrackedSet = {
      addresses: new Set([refAddrBuf.toString("hex")]),
      paymentCredentials: new Set([
        dispute.caseConfig.policyId,
        chain.holders.boundary,
        chain.holders.award,
      ]),
      policies: new Set(),
    };
    const store = openPostgresFactStore({
      securityParameter: 6,
      trackedSet: tracked,
      connection: { connectionString },
    });
    openedStores.push(store);
    expect((await store.start()).kind).toBe("ready");
    expect((await store.initialize(SIM_ORIGIN)).kind).toBe("initialized");

    const sim = new SimChain(simUniverse(), SIM_ORIGIN, tracked);
    const b1 = sim.forward([
      {
        inputs: [sim.outsideInput()],
        outputs: [
          {
            address: scriptAddrBytes(dispute.caseConfig.policyId),
            lovelace: 3_000_000n,
            assets: singleAsset(
              dispute.caseConfig.policyId,
              SDKDa.VALIDATION_CASE_CONFIG_ASSET_NAME,
            ),
            datum: Buffer.from(caseConfigDatumHex, "hex"),
          },
          {
            address: refAddrBuf,
            lovelace: 5_000_000n,
            scriptRef: scriptRawBytes(award.spendingScript),
          },
          {
            address: refAddrBuf,
            lovelace: 5_000_000n,
            scriptRef: scriptRawBytes(prepare.spendingScript),
          },
          {
            address: scriptAddrBytes(chain.holders.award),
            lovelace: 25_000_000n,
            assets: singleAsset(chain.casePolicyId, awardThreadUnit.slice(56)),
            datum: Buffer.from(awardDatumHex, "hex"),
          },
          {
            address: scriptAddrBytes(chain.holders.boundary),
            lovelace: 25_000_000n,
            assets: singleAsset(chain.casePolicyId, resThreadUnit.slice(56)),
            datum: Buffer.from(
              makeBoundaryThreadDatumHex(prover, resCaseId, expiryHeader),
              "hex",
            ),
          },
        ],
        nonce: sim.nonce(),
      },
    ]);
    expect((await applyChainSyncEvent(store, b1.event)).result.kind).toBe(
      "applied",
    );
    const b1TxHash = b1.encoded.txHashes[0]!.toString("hex");
    const b2 = sim.forward([
      {
        inputs: [{ txHash: b1.encoded.txHashes[0]!, index: 4 }],
        outputs: [
          {
            address: scriptAddrBytes(prepare.spendingScriptHash),
            lovelace: 24_500_000n,
            assets: singleAsset(chain.casePolicyId, resThreadUnit.slice(56)),
            datum: Buffer.from(resDatumHex, "hex"),
          },
        ],
        nonce: sim.nonce(),
      },
    ]);
    expect((await applyChainSyncEvent(store, b2.event)).result.kind).toBe(
      "applied",
    );
    const b2TxHash = b2.encoded.txHashes[0]!.toString("hex");

    putLedger([
      {
        txHash: b1TxHash,
        outputIndex: 0,
        address: caseConfigAddr,
        assets: { lovelace: 3_000_000n, [caseConfigUnit]: 1n },
        datum: caseConfigDatumHex,
      },
      {
        txHash: b1TxHash,
        outputIndex: 1,
        address: refWallet.address,
        assets: { lovelace: 5_000_000n },
        scriptRef: award.spendingScript,
      },
      {
        txHash: b1TxHash,
        outputIndex: 2,
        address: refWallet.address,
        assets: { lovelace: 5_000_000n },
        scriptRef: prepare.spendingScript,
      },
      {
        txHash: b1TxHash,
        outputIndex: 3,
        address: award.spendingScriptAddress,
        assets: { lovelace: 25_000_000n, [awardThreadUnit]: 1n },
        datum: awardDatumHex,
      },
      {
        txHash: b2TxHash,
        outputIndex: 0,
        address: prepare.spendingScriptAddress,
        assets: { lovelace: 24_500_000n, [resThreadUnit]: 1n },
        datum: resDatumHex,
      },
    ]);

    const { submitted, journal, plan } = makeRecordingJournal();
    const runWithDb = <A, E>(
      eff: Effect.Effect<
        A,
        E,
        IntentJournal | NodeConfig | SqlClient.SqlClient
      >,
    ) =>
      Effect.runPromise(
        eff.pipe(
          Effect.provideService(IntentJournal, journal),
          Effect.provideService(NodeConfig, {} as never),
          Effect.provide(pgLayer),
        ),
      );

    // 1. `surveyValidationTraceDefense` surfaces BOTH the orphan award thread
    //    AND promotes the untracked `boundary -> prepare` hop via `utxosByOutRef`.
    const survey = await runWithDb(
      surveyValidationTraceDefense({
        chain,
        ourVkh,
        l1SlotConfig: { zeroTime: 0, zeroSlot: 0, slotLength: 1000 },
        cache: new Map(),
        ledgers: { retainedLedger: () => Effect.die("unused") },
        stateQueuePolicyId: "aa".repeat(28),
        protocolParamsPolicyId: "ee".repeat(28),
        lucid,
      }),
    );
    const orphanAward = survey.orphanThreads.find(
      (t) => t.unit === awardThreadUnit,
    );
    const orphanRes = survey.orphanThreads.find(
      (t) => t.unit === resThreadUnit,
    );
    if (
      orphanAward?.facts.kind !== "awarded" ||
      orphanAward.facts.thread === undefined ||
      orphanRes?.facts.kind !== "resolving" ||
      orphanRes.facts.thread === undefined
    )
      throw new Error("expected expirable orphan threads from survey");

    const awardThread = orphanAward.facts.thread;
    const resThread = orphanRes.facts.thread;
    expect(awardThread.holderRole).toBe(VALIDATION_TRACE_AWARD_ROLE);
    expect(resThread.holderRole).toBe(
      DEPLOYMENT_MEMBERS.validationTraceDisputeCekPrepare.reference.role,
    );

    const port = makeSyntheticDefensePort({
      lucid,
      dispute,
      ourVkh,
      baseAddress: funder.address,
      pocketAddress,
      references,
    });

    // 2. `resolveExpiryHolderReference` finds both award & prepare via `l1_outputs_script_ref`.
    const resolvedAward = await runWithDb(
      resolveExpiryHolderReference(port, references, awardThread),
    );
    expect(
      `${resolvedAward.txHash}#${resolvedAward.outputIndex.toString()}`,
    ).toBe(`${b1TxHash}#1`);
    const resolvedPrepare = await runWithDb(
      resolveExpiryHolderReference(port, references, resThread),
    );
    expect(
      `${resolvedPrepare.txHash}#${resolvedPrepare.outputIndex.toString()}`,
    ).toBe(`${b1TxHash}#2`);

    const missingHolder = byContract.get(
      "validationTraceDisputeCekCoreSettle",
    )!;
    await expect(
      runWithDb(
        resolveExpiryHolderReference(port, references, {
          ...resThread,
          holderScriptHash: missingHolder.spendingScriptHash,
          holderRole:
            DEPLOYMENT_MEMBERS.validationTraceDisputeCekCoreSettle.reference
              .role,
        }),
      ),
    ).rejects.toThrow(/V1 validation-trace CEK core settle/u);

    // 3. Before `started_at + D_case`, `playExpiry` returns "not_due".
    expect(
      await runWithDb(
        playExpiry(
          port,
          {
            kind: "expiry",
            deadline: Number.MAX_SAFE_INTEGER,
            thread: awardThread,
          },
          [pocketUtxo],
          plan,
        ),
      ),
    ).toBe("not_due");

    // 4. Advance emulator past `started_at + D_case` and submit both expiries.
    const expiresAfter =
      Number(startedAt) + MIDGARD_VALIDATION_DISPUTE_MAX_DURATION_MS;
    const targetSlots =
      Math.ceil((expiresAfter + 30_000 - emulator.now()) / 1000) + 10;
    emulator.awaitSlot(targetSlots);

    expect(
      await runWithDb(
        playExpiry(
          port,
          {
            kind: "expiry",
            deadline: Number.MAX_SAFE_INTEGER,
            thread: awardThread,
          },
          [pocketUtxo],
          plan,
        ),
      ),
    ).toBe("submitted");
    emulator.awaitBlock(1);

    const pocketAfterFirst = Object.values(emulator.ledger)
      .filter(
        ({ spent, utxo }) =>
          !spent && utxo.address === pocketAddress && utxo.datum === undefined,
      )
      .map(({ utxo }) => utxo);
    expect(
      await runWithDb(
        playExpiry(
          port,
          {
            kind: "expiry",
            deadline: Number.MAX_SAFE_INTEGER,
            thread: resThread,
          },
          pocketAfterFirst,
          plan,
        ),
      ),
    ).toBe("submitted");
    emulator.awaitBlock(1);

    expect(submitted.length).toBe(2);
    const awardTx = inspectExpiryTx(submitted[0]!.cbor);
    expect(awardTx.refOutRefs).toContain(`${b1TxHash}#1`);
    expect(awardTx.spendRedeemerHex).toBe(
      Data.to("SpendReceipt", SDKDa.ValidationAwardSpendRedeemer),
    );
    const resTx = inspectExpiryTx(submitted[1]!.cbor);
    expect(resTx.refOutRefs).toContain(`${b1TxHash}#2`);
    expect(resTx.spendRedeemerHex).toBe(Data.to(new Constr(0, [])));
    expect(
      await lucid.utxosByOutRef([
        { txHash: b1TxHash, outputIndex: 3 },
        { txHash: b2TxHash, outputIndex: 0 },
      ]),
    ).toStrictEqual([]);
  });
});
