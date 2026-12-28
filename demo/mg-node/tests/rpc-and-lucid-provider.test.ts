import { mkdtempSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";

import {
  decodeMidgardUtxo,
  encodeMidgardTxOutput,
  LucidMidgard,
  MidgardNodeProvider,
  outRefToCbor,
} from "@al-ft/lucid-midgard";
import { deriveBridgedL1PolicyId } from "@al-ft/midgard-core/bridged-assets";
import { encodeMidgardProofSubmission } from "@al-ft/midgard-core/cek-proof";
import { hashMidgardVersionedScript } from "@al-ft/midgard-core/codec";
import { MIDGARD_CONSENSUS_LIMITS } from "@al-ft/midgard-core/consensus-profile";
import { NAMED_NETWORK_L1_SLOT_CONFIGS } from "@al-ft/midgard-core/l1-slot-config";
import { EMPTY_LEDGER_ROOT } from "@al-ft/midgard-fault-proofs/ledger-store";
import {
  ALICE_ADDR_BYTES,
  ALICE_KEY,
  buildTestBlock,
  queuedFrom,
} from "@al-ft/midgard-replica/tests/test-block-builder";
import * as SDK from "@al-ft/midgard-sdk/core";
import {
  makeNativeTx,
  makeOutput,
} from "@al-ft/midgard-validation/tests/validation-fixtures";
import { CML } from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import {
  emptyL1EventsReader,
  type L1EventsReader,
} from "../src/projection/l1-events.js";
import { startMgNodeRuntime } from "../src/runtime.js";
import { V1_SUBMISSION_MEDIA_TYPE } from "../src/submit/router.js";
import {
  ALICE_ADDR,
  BOB_ADDR,
  BOB_ADDR_BYTES,
  HUB_ORACLE_POLICY_ID,
  makeOutRef,
  MutableTestChainSource,
} from "./support/chain-fixture.js";

// (program 1.1.0 (lam context (con unit ()))): valid PlutusV3 always-succeeds script.
const PLUTUS_V3_ALWAYS_SUCCEEDS = Buffer.from("450101002499", "hex");
const PLUTUS_V3_SCRIPT_HASH = hashMidgardVersionedScript({
  language: "PlutusV3",
  scriptBytes: PLUTUS_V3_ALWAYS_SUCCEEDS,
});
const PLUTUS_V3_SCRIPT_ADDR = CML.EnterpriseAddress.new(
  0,
  CML.Credential.new_script(CML.ScriptHash.from_hex(PLUTUS_V3_SCRIPT_HASH)),
)
  .to_address()
  .to_bech32();

describe("mg-node public HTTP RPC, local /tx/evaluate (+additionalUtxos), and /submit router (#1004)", () => {
  it("serves full lucid-midgard provider reads, evaluates chained PlutusV3 via additionalUtxos, and routes /submit with active-operator failover", async () => {
    const dep1Tx = "c1".repeat(32);
    const dep2Tx = "c2".repeat(32);
    const dep1Ref = makeOutRef(dep1Tx, 0);
    const dep2Ref = makeOutRef(dep2Tx, 0);

    const b1 = await buildTestBlock({
      prevHeaderHash: SDK.GENESIS_HEADER_HASH,
      preLedger: new Map(),
      endTime: 10_000n,
      actions: [
        {
          kind: "deposit",
          outRef: dep1Ref,
          txHashHex: dep1Tx,
          outputIndex: 0,
          addressBytes: ALICE_ADDR_BYTES,
        },
        {
          kind: "deposit",
          outRef: dep2Ref,
          txHashHex: dep2Tx,
          outputIndex: 0,
          addressBytes: ALICE_ADDR_BYTES,
        },
      ],
    });
    const b2 = await buildTestBlock({
      prevHeaderHash: b1.headerHash,
      preLedger: b1.postLedger,
      endTime: 20_000n,
      actions: [
        {
          kind: "tx",
          spend: [dep1Ref],
          recipientBytes: BOB_ADDR_BYTES,
        },
      ],
    });

    const chain = new MutableTestChainSource();
    chain.addBlock(b1);
    chain.addBlock(b2);
    chain.setCanonical({
      tipHeight: 200,
      tipSlot: 2_000,
      confirmed: {
        headerHash: SDK.GENESIS_HEADER_HASH,
        utxosRoot: EMPTY_LEDGER_ROOT,
        endTimeMs: 0n,
        isFinal: true,
      },
      queue: [
        queuedFrom(b1, "safe", 1_900, 190),
        queuedFrom(b2, "landed", 1_990, 199),
      ],
    });

    // Simulate a pending withdrawal locking Bob's output until cleared
    const bobOutRef = makeOutRef(b2.txIds[0]!, 0);
    const pendingWithdrawals = new Set<string>([bobOutRef.toString("hex")]);
    const depositEventIdHex = b1.depositEventIds[0]!;
    const bridgedL1Policy = "aa".repeat(28);
    const bridgedL2Policy = deriveBridgedL1PolicyId(bridgedL1Policy);
    let spoofBridgedPolicies = false;
    const l1Events: L1EventsReader = {
      ...emptyL1EventsReader,
      pendingWithdrawals: async () => ({
        size: pendingWithdrawals.size,
        excludes: (ref) => pendingWithdrawals.has(ref),
      }),
      bridgedPolicies: async (l2PolicyIds) => {
        if (spoofBridgedPolicies) {
          return { [bridgedL2Policy]: "bb".repeat(28) };
        }
        if (l2PolicyIds.includes(bridgedL2Policy)) {
          return { [bridgedL2Policy]: bridgedL1Policy };
        }
        return {};
      },
      lookupDeposit: async (query) => {
        if (
          query.eventId?.toString("hex") === depositEventIdHex ||
          query.cardanoTxHash?.toString("hex") === dep1Tx
        ) {
          if (
            query.eventId !== undefined &&
            query.cardanoTxHash !== undefined &&
            query.cardanoTxHash.toString("hex") !== dep1Tx
          ) {
            return { kind: "conflict", message: "mismatch" };
          }
          return {
            kind: "found",
            deposit: {
              eventIdHex: depositEventIdHex,
              eventInfoHex: "d87980",
              inclusionTimeMs: 10_000,
              cardanoTxHashHex: dep1Tx,
              ledgerOutputHex: b1.postLedger
                .get(dep1Ref.toString("hex"))!
                .toString("hex"),
              ledgerAddress: ALICE_ADDR,
              retiredReason: null,
            },
          };
        }
        return { kind: "not_found", message: "Deposit not found" };
      },
    };

    // Mock multi-operator sequencer submit endpoints
    const activeOperatorKey = "op-b";
    let opBStatus = 202;
    const submitCalls: { url: string; clientIp: string | null }[] = [];
    const mockSubmitFetch = async (
      input: string | URL,
      init?: RequestInit,
    ): Promise<Response> => {
      const url = String(input);
      const headers = new Headers(init?.headers);
      submitCalls.push({ url, clientIp: headers.get("x-midgard-client-ip") });
      if (url.startsWith("http://seq-b.local") && opBStatus === 503) {
        return new Response(JSON.stringify({ error: "busy" }), {
          status: 503,
          headers: { "content-type": "application/json", "retry-after": "5" },
        });
      }
      if (url.startsWith("http://seq-b.local") && opBStatus === 409) {
        return new Response(
          JSON.stringify({ error: "E_INPUT_SPENT", txId: "00".repeat(32) }),
          { status: 409, headers: { "content-type": "application/json" } },
        );
      }
      // Return valid submit ack matching the submitted txId
      const bodyBytes = Buffer.from(init?.body as Uint8Array);
      const txId = submittedTxIdForMock;
      return new Response(
        JSON.stringify({
          txId,
          status: "queued",
          firstSeenAt: new Date(0).toISOString(),
          lastSeenAt: new Date(0).toISOString(),
          duplicate: false,
          receivedBytes: bodyBytes.length,
        }),
        { status: 202, headers: { "content-type": "application/json" } },
      );
    };
    let submittedTxIdForMock = "00".repeat(32);

    const dir = mkdtempSync(join(tmpdir(), "mg-node-rpc-"));
    const runtime = await startMgNodeRuntime({
      dataDir: join(dir, "node"),
      source: chain.source(),
      l1Events,
      protocolInfo: {
        hubOraclePolicyId: HUB_ORACLE_POLICY_ID,
        network: "Preprod",
        protocolParams: async () => ({
          l1SlotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
          minFeeA: 0n,
          minFeeB: 0n,
        }),
        maxSubmitTxCborBytes: MIDGARD_CONSENSUS_LIMITS.maxTxCanonicalCborBytes,
      },
      http: { host: "127.0.0.1", port: 0 },
      submit: {
        endpoints: [
          { operatorKey: "op-a", url: "http://seq-a.local" },
          { operatorKey: "op-b", url: "http://seq-b.local" },
        ],
        activeOperatorKey: async () => activeOperatorKey,
        forwardClientIp: true,
        fetch: mockSubmitFetch,
      },
    });

    try {
      expect((await runtime.sync()).status).toBe("synced");
      const baseUrl = `http://${runtime.httpAddress!.host}:${runtime.httpAddress!.port}`;

      // 1. Full MidgardNodeProvider read surface (zero calls hit any sequencer!)
      const provider = await MidgardNodeProvider.create({ endpoint: baseUrl });
      const info = await provider.getProtocolInfo();
      expect(info.hubOraclePolicyId).toBe(HUB_ORACLE_POLICY_ID);
      // The clock's slot, whatever block the node has followed to.
      const { zeroTime, zeroSlot } = NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod;
      const clockSlot = zeroSlot + Math.floor((Date.now() - zeroTime) / 1_000);
      expect(Math.abs(Number(info.currentSlot) - clockSlot)).toBeLessThan(5);

      // Alice sees dep2Ref; Bob's output is filtered out while pending withdrawal is active
      const aliceUtxos = await provider.getUtxos(ALICE_ADDR);
      expect(aliceUtxos).toHaveLength(1);
      expect(aliceUtxos[0]!.txHash).toBe(dep2Tx);
      expect(await provider.getUtxos(BOB_ADDR)).toHaveLength(0);

      // Clear pending withdrawal -> Bob immediately sees output via getUtxos / getUtxoByOutRef / getUtxosByOutRefs
      pendingWithdrawals.clear();
      expect(await provider.getUtxos(BOB_ADDR)).toHaveLength(1);
      expect(
        (
          await provider.getUtxoByOutRef({
            txHash: b2.txIds[0]!,
            outputIndex: 0,
          })
        )?.txHash,
      ).toBe(b2.txIds[0]!);
      expect(
        await provider.getUtxosByOutRefs([
          { txHash: dep2Tx, outputIndex: 0 },
          { txHash: b2.txIds[0]!, outputIndex: 0 },
        ]),
      ).toHaveLength(2);

      // Blocks pagination + GET /block + GET /tx
      const page1 = await provider.blocks({ limit: 1 });
      expect(page1.blocks).toHaveLength(1);
      expect(page1.blocks[0]!.headerHash).toBe(b2.headerHash);
      expect(page1.blocks[0]!.headLevel).toBe("landed");
      expect(page1.nextCursor).not.toBeNull();
      const page2 = await provider.blocks({
        limit: 1,
        cursor: page1.nextCursor!,
      });
      expect(page2.blocks[0]!.headerHash).toBe(b1.headerHash);
      expect(page2.blocks[0]!.headLevel).toBe("safe");
      expect(page2.nextCursor).toBeNull();

      const blockRes = await fetch(
        `${baseUrl}/block?header_hash=${b2.headerHash}`,
      );
      expect(blockRes.status).toBe(200);
      expect(((await blockRes.json()) as { hashes: string[] }).hashes).toEqual([
        b2.txIds[0]!,
      ]);

      const txRes = await fetch(`${baseUrl}/tx?tx_hash=${b2.txIds[0]!}`);
      expect(txRes.status).toBe(200);
      expect(((await txRes.json()) as { headLevel: string }).headLevel).toBe(
        "landed",
      );
      expect(
        (await fetch(`${baseUrl}/tx?tx_hash=${b2.txIds[0]!}&head=safe`)).status,
      ).toBe(404);

      // TxStatus reports explicit headLevel & confirmedLedgerFinalized
      const status = await provider.getTxStatus(b2.txIds[0]!);
      expect(status).toEqual({
        kind: "committed",
        txId: b2.txIds[0]!,
        headLevel: "landed",
        headerHash: b2.headerHash,
        confirmedLedgerFinalized: false,
      });
      const batchStatuses = await provider.getTxStatuses([
        b2.txIds[0]!,
        "ff".repeat(32),
      ]);
      expect(batchStatuses[0]!.kind).toBe("committed");
      expect(batchStatuses[1]!.kind).toBe("not_found");

      // Deposit status & opt-in /txs disabled by default
      const depRes = await fetch(
        `${baseUrl}/deposit-status?cardanoTxHash=${dep1Tx}`,
      );
      expect(depRes.status).toBe(200);
      expect(await depRes.json()).toMatchObject({
        eventId: depositEventIdHex,
        projectedHeaderHash: b1.headerHash,
        status: "projected",
        headLevel: "safe",
      });
      expect((await fetch(`${baseUrl}/deposit-status`)).status).toBe(400);
      expect(
        (await fetch(`${baseUrl}/deposit-status?eventId=deadbeef`)).status,
      ).toBe(400);

      // Batch outref lookup needs the explicit selector and distinct outrefs
      const postOutRefs = (query: string, body: unknown) =>
        fetch(`${baseUrl}/utxos${query}`, {
          method: "POST",
          headers: { "content-type": "application/json" },
          body: JSON.stringify(body),
        });
      const dep1Label = `${dep1Tx}#0`;
      expect((await postOutRefs("", [dep1Label])).status).toBe(400);
      expect(
        (await postOutRefs("?by-outrefs", [dep1Label, dep1Label])).status,
      ).toBe(400);
      expect((await postOutRefs("?by-outrefs", [dep1Label])).status).toBe(200);
      expect((await fetch(`${baseUrl}/txs?address=${ALICE_ADDR}`)).status).toBe(
        501,
      );

      // 2. Chained PlutusV3 local evaluation via `additionalUtxos` on real Rust UPLC pool!
      // Suppose unconfirmed Tx A produced a PlutusV3 script UTxO `chainedScriptUtxo`.
      // Without additionalUtxos, mg-node doesn't have it yet; with additionalUtxos,
      // mg-node evaluates Tx B locally and returns real non-zero Rust CEK ex-units!
      const chainedOutRef = { txHash: "77".repeat(32), outputIndex: 0 };
      const chainedScriptUtxo = decodeMidgardUtxo({
        outRef: chainedOutRef,
        outRefCbor: outRefToCbor(chainedOutRef),
        outputCbor: encodeMidgardTxOutput(PLUTUS_V3_SCRIPT_ADDR, {
          lovelace: 2_000_000n,
        }),
      });
      const lucid = await LucidMidgard.new(provider, {
        network: "Preprod",
        networkId: 0,
      });
      const draftTxB = await lucid
        .newTx()
        .attach.Script({
          kind: "plutus-v3",
          language: "PlutusV3",
          script: PLUTUS_V3_ALWAYS_SUCCEEDS,
        })
        .collectFrom([chainedScriptUtxo], {
          data: Buffer.from([0x80]),
          exUnits: { mem: 1n, steps: 1n },
        })
        .pay.ToAddress(ALICE_ADDR, { lovelace: 2_000_000n })
        .complete({ fee: 0n, localValidation: "none" });
      const draftTxBHex = draftTxB.toCBOR();

      // Without additionalUtxos -> 422 missing input
      await expect(provider.evaluateTx(draftTxBHex)).rejects.toMatchObject({
        statusCode: 422,
      });
      // With additionalUtxos -> 200 real Rust CEK ex-units!
      const budgets = await provider.evaluateTx(draftTxBHex, {
        additionalUtxos: [chainedScriptUtxo],
      });
      expect(budgets).toHaveLength(1);
      expect(budgets[0]!.tag).toBe(0);
      expect(budgets[0]!.index).toBe(0n);
      expect(budgets[0]!.memory).toBeGreaterThan(0n);
      expect(budgets[0]!.steps).toBeGreaterThan(0n);

      // 3. Multi-operator POST /submit routing + failover
      const submitSample = makeNativeTx({
        spendInputs: [dep2Ref],
        referenceInputs: [],
        outputs: [makeOutput(1_000_000n, ALICE_ADDR_BYTES)],
        privateKey: ALICE_KEY,
      });
      submittedTxIdForMock = submitSample.txId.toString("hex");
      const submitHex = submitSample.txCbor.toString("hex");

      // Active operator is op-b -> hits seq-b.local first
      submitCalls.length = 0;
      const ack1 = await provider.submitTx(submitHex);
      expect(ack1.status).toBe("queued");
      expect(submitCalls.map((c) => c.url)).toEqual([
        "http://seq-b.local/submit",
      ]);
      expect(submitCalls[0]!.clientIp).toBeTruthy();

      // Active operator op-b returns 503 -> fails over automatically to seq-a.local
      submitCalls.length = 0;
      opBStatus = 503;
      const ack2 = await provider.submitTx(submitHex);
      expect(ack2.status).toBe("queued");
      expect(submitCalls.map((c) => c.url)).toEqual([
        "http://seq-b.local/submit",
        "http://seq-a.local/submit",
      ]);

      // Active operator op-b returns deterministic 409 -> NO failover
      submitCalls.length = 0;
      opBStatus = 409;
      const raw409 = await fetch(`${baseUrl}/submit`, {
        method: "POST",
        headers: { "content-type": V1_SUBMISSION_MEDIA_TYPE },
        body: encodeMidgardProofSubmission({
          transactionCbor: submitSample.txCbor,
        }),
      });
      expect(raw409.status).toBe(409);
      expect(submitCalls.map((c) => c.url)).toEqual([
        "http://seq-b.local/submit",
      ]);

      // 4. GET /bridged-policies lookup, batching (>100), validation & preimage verification
      const missingPolicyRes = await fetch(`${baseUrl}/bridged-policies`);
      expect(missingPolicyRes.status).toBe(400);
      expect(await provider.getBridgedPolicies([])).toEqual({});
      expect(await provider.getBridgedPolicies([bridgedL2Policy])).toEqual({
        [bridgedL2Policy]: bridgedL1Policy,
      });
      expect(await provider.getBridgedPolicies(["cc".repeat(28)])).toEqual({});
      // Chunking >100 unique IDs (plus duplicates) across multiple bounded HTTP requests
      const batchQuery = [
        ...Array.from(
          { length: 104 },
          (_, i) => `${i.toString(16).padStart(4, "0")}${"cc".repeat(26)}`,
        ),
        bridgedL2Policy,
        bridgedL2Policy,
      ];
      expect(await provider.getBridgedPolicies(batchQuery)).toEqual({
        [bridgedL2Policy]: bridgedL1Policy,
      });
      const badPolicyRes = await fetch(
        `${baseUrl}/bridged-policies?l2_policy_id=nothex`,
      );
      expect(badPolicyRes.status).toBe(400);
      spoofBridgedPolicies = true;
      await expect(
        provider.getBridgedPolicies([bridgedL2Policy]),
      ).rejects.toMatchObject({
        message: "Invalid /bridged-policies payload",
        detail: expect.stringMatching(/does not derive bridged L2 policy/u),
      });
      spoofBridgedPolicies = false;
    } finally {
      await runtime.close();
      rmSync(dir, { recursive: true, force: true });
    }
  });
});
