/**
 * Validation-trace defender catalog, follower discovery, and expiry decision
 * tests for `award` and all one-step `resolution` holders — including orphan
 * threads whose case output is already gone.
 */
import { MIDGARD_VALIDATION_DISPUTE_MAX_DURATION_MS } from "@al-ft/midgard-core";
import {
  DEPLOYMENT_MEMBERS,
  deploymentMembersForFamily,
} from "@al-ft/midgard-core/deployment-manifest-identity";
import { validationTraceThreadTokenName } from "@al-ft/midgard-fault-proofs/validation-trace-dispute/defender";
import {
  applyChainSyncEvent,
  type FactStore,
  openSqliteFactStore,
  type TrackedSet,
} from "@al-ft/midgard-l1-follower";
import {
  SIM_ORIGIN,
  SimChain,
  simUniverse,
} from "@al-ft/midgard-l1-follower/testing";
import type * as SDKDa from "@al-ft/midgard-sdk/da";
import { Constr } from "@lucid-evolution/lucid";
import { afterEach, describe, expect, it } from "vitest";

import { protocolPaymentCredentials } from "../src/services/intent-journal.tracked-set.js";
import { decideValidationTraceDefense } from "../src/validation-trace-defense/decide.js";
import {
  readDefenseFactsIn,
  validationTraceDefenseChain,
} from "../src/validation-trace-defense/discovery.js";
import {
  VALIDATION_TRACE_AWARD_ROLE,
  type ValidationTraceExpirableThread,
  validationTraceResolutionHolders,
} from "../src/validation-trace-defense/holders.js";
import type {
  DefenseCase,
  DefenseSurvey,
} from "../src/validation-trace-defense/survey.js";
import {
  buildSyntheticDispute,
  makeBoundaryThreadDatumHex,
  makeCaseDatumHex,
  makeStepDatumHex,
  NON_RESOLUTION_SPEND,
  scriptAddrBytes,
  singleAsset,
} from "./validation-trace-defense-expiry.fixture.js";

const openedStores: FactStore[] = [];
afterEach(async () => {
  await Promise.all(openedStores.splice(0).map((s) => s.close()));
});

describe("validation-trace defender expiry for award and resolution holders", () => {
  it("indexes every deployed resolution spend holder from the manifest catalog", () => {
    const { dispute, byContract } = buildSyntheticDispute();
    const expectedResolution = deploymentMembersForFamily(
      "validationTraceDispute",
    ).filter(
      (contract) =>
        DEPLOYMENT_MEMBERS[contract].purpose === "spend" &&
        !NON_RESOLUTION_SPEND.has(contract),
    );
    expect(expectedResolution.length).toBeGreaterThanOrEqual(209);

    const catalog = validationTraceResolutionHolders(dispute);
    expect(catalog.size).toBe(expectedResolution.length);
    for (const contract of expectedResolution) {
      const validator = byContract.get(contract)!;
      const entry = catalog.get(validator.spendingScriptHash);
      expect(entry).toBeDefined();
      expect(entry!.contract).toBe(contract);
      expect(entry!.role).toBe(DEPLOYMENT_MEMBERS[contract].reference?.role);
      expect(entry!.script).toStrictEqual(validator.spendingScript);
    }
    for (const excluded of NON_RESOLUTION_SPEND) {
      const validator = byContract.get(excluded)!;
      expect(catalog.has(validator.spendingScriptHash)).toBe(false);
    }

    const dummyProtocol = (tag: string) => ({
      spendingScriptHash: tag.padEnd(56, "0").slice(0, 56),
    });
    const tracked = new Set(
      protocolPaymentCredentials({
        protocolParams: dummyProtocol("ee"),
        hubOracle: dummyProtocol("01"),
        correctionLock: dummyProtocol("02"),
        stateQueue: dummyProtocol("03"),
        scheduler: dummyProtocol("04"),
        registeredOperators: dummyProtocol("05"),
        activeOperators: dummyProtocol("06"),
        retiredOperators: dummyProtocol("07"),
        fraudProofCatalogue: dummyProtocol("08"),
        fraudProof: dummyProtocol("09"),
        deposit: dummyProtocol("0a"),
        withdrawal: dummyProtocol("0b"),
        txOrder: dummyProtocol("0c"),
        reserve: dummyProtocol("0d"),
        feeAccounts: dummyProtocol("0e"),
        fraudProofContracts: { validationTraceDispute: dispute },
      }),
    );
    for (const hash of catalog.keys()) expect(tracked.has(hash)).toBe(true);
  });

  it("discovers live-case and orphan threads at award and resolution holders, plus untracked boundary->prepare hops", async () => {
    const { dispute, byContract } = buildSyntheticDispute();
    const chain = validationTraceDefenseChain(dispute);
    const ourVkh = "11".repeat(28);
    const otherVkh = "22".repeat(28);
    const prover = "33".repeat(28);
    const startedAt = 1_700_000_000_000n;
    const expiryHeader: SDKDa.ThreadExpiryHeader = {
      started_at: startedAt,
      defender_vkh: ourVkh,
      thread_expiry_v1: dispute.threadExpiry.withdrawalScriptHash,
    };
    const otherHeader: SDKDa.ThreadExpiryHeader = {
      ...expiryHeader,
      defender_vkh: otherVkh,
    };

    const prepare = byContract.get("validationTraceDisputeCekPrepare")!;
    const compute = byContract.get("validationTraceDisputeCekCoreCompute")!;
    const settle = byContract.get("validationTraceDisputeCekContextSettle")!;

    const tracked: TrackedSet = {
      addresses: new Set(),
      paymentCredentials: new Set([
        chain.caseCredential,
        chain.holders.game,
        chain.holders.timeout,
        chain.holders.boundary,
        chain.holders.award,
        prepare.spendingScriptHash,
        compute.spendingScriptHash,
        settle.spendingScriptHash,
      ]),
      policies: new Set(),
    };
    const store = openSqliteFactStore({
      path: ":memory:",
      securityParameter: 6,
      trackedSet: tracked,
    });
    openedStores.push(store);
    expect((await store.start()).kind).toBe("ready");
    expect((await store.initialize(SIM_ORIGIN)).kind).toBe("initialized");

    const sim = new SimChain(simUniverse(), SIM_ORIGIN, tracked);
    const caseAwardId = "a1".repeat(32);
    const caseResId = "a2".repeat(32);
    const orphanAwardId = "b1".repeat(32);
    const orphanResId = "b2".repeat(32);
    const otherOrphanId = "b3".repeat(32);

    const caseAsset = (assetHex: string) =>
      singleAsset(chain.casePolicyId, assetHex);
    const threadAsset = (caseId: string, vkh: string) =>
      singleAsset(
        chain.casePolicyId,
        validationTraceThreadTokenName(caseId, vkh),
      );
    const caseDatumBuf = Buffer.from(
      makeCaseDatumHex(prover, startedAt),
      "hex",
    );
    const stepNoneBuf = Buffer.from(
      makeStepDatumHex(prover, new Constr(1, []), expiryHeader),
      "hex",
    );

    const { event } = sim.forward([
      {
        inputs: [sim.outsideInput()],
        outputs: [
          {
            address: scriptAddrBytes(chain.caseCredential),
            lovelace: 3_000_000n,
            assets: caseAsset(caseAwardId),
            datum: caseDatumBuf,
          },
          {
            address: scriptAddrBytes(chain.holders.award),
            lovelace: 25_000_000n,
            assets: threadAsset(caseAwardId, ourVkh),
            datum: Buffer.from(
              makeStepDatumHex(
                prover,
                new Constr(0, [new Constr(0, [1n])]),
                expiryHeader,
              ),
              "hex",
            ),
          },
          {
            address: scriptAddrBytes(chain.caseCredential),
            lovelace: 3_000_000n,
            assets: caseAsset(caseResId),
            datum: caseDatumBuf,
          },
          {
            address: scriptAddrBytes(compute.spendingScriptHash),
            lovelace: 25_000_000n,
            assets: threadAsset(caseResId, ourVkh),
            datum: stepNoneBuf,
          },
          {
            address: scriptAddrBytes(chain.holders.award),
            lovelace: 22_000_000n,
            assets: threadAsset(orphanAwardId, ourVkh),
            datum: stepNoneBuf,
          },
          {
            address: scriptAddrBytes(prepare.spendingScriptHash),
            lovelace: 22_000_000n,
            assets: threadAsset(orphanResId, ourVkh),
            datum: stepNoneBuf,
          },
          {
            address: scriptAddrBytes(settle.spendingScriptHash),
            lovelace: 22_000_000n,
            assets: threadAsset(otherOrphanId, otherVkh),
            datum: Buffer.from(
              makeStepDatumHex(prover, new Constr(1, []), otherHeader),
              "hex",
            ),
          },
        ],
        nonce: sim.nonce(),
      },
    ]);
    expect((await applyChainSyncEvent(store, event)).result.kind).toBe(
      "applied",
    );

    const facts = await store.transaction("read", (tx) =>
      readDefenseFactsIn(tx, store.dialect, { chain, ourVkh }),
    );
    const byUnit = new Map(facts.threads.map((t) => [t.unit, t] as const));
    const unitOf = (caseId: string) =>
      chain.casePolicyId + validationTraceThreadTokenName(caseId, ourVkh);

    const liveAward = byUnit.get(unitOf(caseAwardId))!;
    expect(liveAward.facts.kind).toBe("awarded");
    if (liveAward.facts.kind !== "awarded") throw new Error("expected awarded");
    expect(liveAward.facts.thread).toMatchObject({
      unit: unitOf(caseAwardId),
      at: "award",
      holderScriptHash: chain.holders.award,
      holderRole: VALIDATION_TRACE_AWARD_ROLE,
      expiryHeader,
    });

    const liveRes = byUnit.get(unitOf(caseResId))!;
    expect(liveRes.facts.kind).toBe("resolving");
    if (liveRes.facts.kind !== "resolving")
      throw new Error("expected resolving");
    expect(liveRes.facts.thread).toMatchObject({
      unit: unitOf(caseResId),
      at: "resolution",
      holderScriptHash: compute.spendingScriptHash,
      holderRole:
        DEPLOYMENT_MEMBERS.validationTraceDisputeCekCoreCompute.reference.role,
      expiryHeader,
    });

    const orphanAward = byUnit.get(unitOf(orphanAwardId))!;
    expect(orphanAward.caseId).toBeUndefined();
    expect(orphanAward.facts.kind).toBe("awarded");
    if (orphanAward.facts.kind !== "awarded")
      throw new Error("expected awarded");
    expect(orphanAward.facts.thread?.at).toBe("award");
    expect(orphanAward.facts.thread?.expiryHeader).toStrictEqual(expiryHeader);

    const orphanRes = byUnit.get(unitOf(orphanResId))!;
    expect(orphanRes.caseId).toBeUndefined();
    expect(orphanRes.facts.kind).toBe("resolving");
    if (orphanRes.facts.kind !== "resolving")
      throw new Error("expected resolving");
    expect(orphanRes.facts.thread?.at).toBe("resolution");
    expect(orphanRes.facts.thread?.holderScriptHash).toBe(
      prepare.spendingScriptHash,
    );
    expect(orphanRes.facts.thread?.expiryHeader).toStrictEqual(expiryHeader);

    expect(
      byUnit.has(
        chain.casePolicyId +
          validationTraceThreadTokenName(otherOrphanId, otherVkh),
      ),
    ).toBe(false);

    // Untracked boundary -> prepare hop when follower tracks only core + award
    const coreOnlyTracked: TrackedSet = {
      addresses: new Set(),
      paymentCredentials: new Set([
        chain.caseCredential,
        chain.holders.game,
        chain.holders.timeout,
        chain.holders.boundary,
        chain.holders.award,
      ]),
      policies: new Set(),
    };
    const coreStore = openSqliteFactStore({
      path: ":memory:",
      securityParameter: 6,
      trackedSet: coreOnlyTracked,
    });
    openedStores.push(coreStore);
    expect((await coreStore.start()).kind).toBe("ready");
    expect((await coreStore.initialize(SIM_ORIGIN)).kind).toBe("initialized");
    const coreSim = new SimChain(simUniverse(), SIM_ORIGIN, coreOnlyTracked);
    const untrackedCaseId = "c1".repeat(32);
    const b1 = coreSim.forward([
      {
        inputs: [coreSim.outsideInput()],
        outputs: [
          {
            address: scriptAddrBytes(chain.holders.boundary),
            lovelace: 25_000_000n,
            assets: threadAsset(untrackedCaseId, ourVkh),
            datum: Buffer.from(
              makeBoundaryThreadDatumHex(prover, untrackedCaseId, expiryHeader),
              "hex",
            ),
          },
        ],
        nonce: coreSim.nonce(),
      },
    ]);
    expect((await applyChainSyncEvent(coreStore, b1.event)).result.kind).toBe(
      "applied",
    );
    const b2 = coreSim.forward([
      {
        inputs: [{ txHash: b1.encoded.txHashes[0]!, index: 0 }],
        outputs: [
          {
            address: scriptAddrBytes(prepare.spendingScriptHash),
            lovelace: 24_500_000n,
            assets: threadAsset(untrackedCaseId, ourVkh),
            datum: stepNoneBuf,
          },
        ],
        nonce: coreSim.nonce(),
      },
    ]);
    expect((await applyChainSyncEvent(coreStore, b2.event)).result.kind).toBe(
      "applied",
    );
    const untrackedFacts = await coreStore.transaction("read", (tx) =>
      readDefenseFactsIn(tx, coreStore.dialect, { chain, ourVkh }),
    );
    const candidate = untrackedFacts.threads.find(
      (t) => t.unit === unitOf(untrackedCaseId),
    );
    expect(candidate?.facts).toStrictEqual({
      kind: "resolving",
      untrackedOutRef: {
        txHash: b2.encoded.txHashes[0]!.toString("hex"),
        outputIndex: 0,
      },
    });
  });

  it("schedules expiry for awarded and resolving threads strictly past started_at + D_case", () => {
    const startedAt = 1_700_000_000_000n;
    const expiresAfter =
      Number(startedAt) + MIDGARD_VALIDATION_DISPUTE_MAX_DURATION_MS;
    const header: SDKDa.ThreadExpiryHeader = {
      started_at: startedAt,
      defender_vkh: "11".repeat(28),
      thread_expiry_v1: "44".repeat(28),
    };
    const makeExpirable = (
      unit: string,
      at: "award" | "resolution",
    ): ValidationTraceExpirableThread => ({
      utxo: {
        txHash: "12".repeat(32),
        outputIndex: 0,
        address: "addr_test1dummy",
        assets: { lovelace: 25_000_000n, [unit]: 1n },
        datum: makeStepDatumHex("33".repeat(28), new Constr(1, []), header),
      },
      outRef: `${"12".repeat(32)}#0`,
      unit,
      at,
      holderScriptHash: "55".repeat(28),
      expiryHeader: header,
    });

    const liveAward = makeExpirable("aa".repeat(28) + "01".repeat(32), "award");
    const liveRes = makeExpirable(
      "aa".repeat(28) + "02".repeat(32),
      "resolution",
    );
    const orphanAward = makeExpirable(
      "aa".repeat(28) + "03".repeat(32),
      "award",
    );
    const orphanRes = makeExpirable(
      "aa".repeat(28) + "04".repeat(32),
      "resolution",
    );

    const dummyCase = (
      caseUnit: string,
      thread: DefenseCase["thread"],
    ): DefenseCase =>
      ({
        caseUnit,
        caseId: caseUnit.slice(56),
        thread,
        defended: true,
        priorDefenders: [],
        outcome: undefined,
      }) as unknown as DefenseCase;

    const survey: DefenseSurvey = {
      point: { slot: 10, hash: "00".repeat(32) },
      cases: [
        dummyCase("aa".repeat(28) + "11".repeat(32), {
          kind: "awarded",
          thread: liveAward,
        }),
        dummyCase("aa".repeat(28) + "12".repeat(32), {
          kind: "resolving",
          thread: liveRes,
        }),
      ],
      orphanThreads: [
        {
          caseId: undefined,
          unit: orphanAward.unit,
          facts: { kind: "awarded", thread: orphanAward },
        },
        {
          caseId: undefined,
          unit: orphanRes.unit,
          facts: { kind: "resolving", thread: orphanRes },
        },
      ],
    };

    const atBoundary = decideValidationTraceDefense(survey, expiresAfter);
    expect(atBoundary.work).toStrictEqual([]);
    expect(atBoundary.states.map((s) => s.state)).toStrictEqual([
      "validation-trace-defense-thread-lost",
      "validation-trace-defense-one-step",
      "validation-trace-defense-thread-lost",
      "validation-trace-defense-one-step",
    ]);

    const expired = decideValidationTraceDefense(survey, expiresAfter + 1);
    expect(expired.states).toStrictEqual([]);
    expect(
      expired.work.map((w) =>
        w.kind === "expiry" ? [w.kind, w.thread.unit, w.thread.at] : [w.kind],
      ),
    ).toStrictEqual([
      ["expiry", liveAward.unit, "award"],
      ["expiry", liveRes.unit, "resolution"],
      ["expiry", orphanAward.unit, "award"],
      ["expiry", orphanRes.unit, "resolution"],
    ]);
  });
});
