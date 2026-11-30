/**
 * A tx's Phase A candidate is made once, where the tx is checked, and read
 * back where the tx-queue processor takes the tx from the pending pool. The
 * candidate read back is the one Phase A gives for the same bytes at the tx's
 * admission order and time, and Phase B judges it the same.
 */
import { ledgerEd25519SignatureReady } from "@al-ft/midgard-core";
import { encodeMidgardTxOutput } from "@al-ft/midgard-core/codec";
import { MIDGARD_CONSENSUS_LIMITS } from "@al-ft/midgard-core/consensus-profile";
import { NAMED_NETWORK_L1_SLOT_CONFIGS } from "@al-ft/midgard-core/l1-slot-config";
import { MidgardRedeemerTag } from "@al-ft/midgard-validation/midgard-redeemers";
import { validatePhaseASingle } from "@al-ft/midgard-validation/phase-a";
import { runPhaseBValidationWithPatch } from "@al-ft/midgard-validation/phase-b";
import {
  type PhaseAValidatedTx,
  RejectCodes,
} from "@al-ft/midgard-validation/types";
import { Effect, Either } from "effect";
import { afterAll, beforeAll, describe, expect, it } from "vitest";

import {
  hashScriptWitness,
  makeMintPreimageCbor,
  makeNativeTx,
  makeOutput,
  makeRedeemersCbor,
  nativeScriptWitness,
  outRefFromByte,
  plutusV3ScriptWitness,
  TEST_ADDRESS_BYTES,
  TEST_SIGNER_HASH,
} from "../../midgard-validation/tests/validation-fixtures.js";
import { buildLoadTxShape } from "../scripts/submit-ingress-load.tx.mjs";
import type { SubmissionCheckConfig } from "../src/commands/http/submission-check.js";
import { checkSubmittedTransaction } from "../src/commands/http/transaction-admission.js";
import {
  candidateOfEncodedMaterial,
  decodeCommitMaterial,
} from "../src/mpf/commit-material.js";
import { encodeTransactionRootValue } from "../src/mpf/ledger-hydration.js";
import { UNKNOWN_SPENDABLE_VIEW } from "../src/services/admission-input-claims.js";
import {
  DEFAULT_PENDING_POOL_MAX_BYTES,
  DEFAULT_PENDING_POOL_MAX_TXS,
} from "../src/services/config.admission-backlog.js";
import {
  makePendingPool,
  type PendingTx,
} from "../src/services/pending-pool.js";
import { createSubmitCheckPool } from "../src/services/submit-check-pool.js";
import {
  alwaysSucceedsScriptBytes,
  buildAdversarialCorpus,
  injectDefensiveCycle,
  normalizeVerdict,
} from "./validation-worker-pool.build-adversarial-corpus.js";

const config: SubmissionCheckConfig = {
  maxSubmitTxCborBytes: MIDGARD_CONSENSUS_LIMITS.maxTxCanonicalCborBytes,
  rules: {
    expectedNetworkId: 0n,
    minFeeA: 0n,
    minFeeB: 0n,
    slotConfig: { ...NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod },
  },
};

const checkPool = createSubmitCheckPool({
  size: 2,
  maxQueued: 64,
  maxQueuedBytes: MIDGARD_CONSENSUS_LIMITS.maxDaPayloadBytes,
  config,
});
afterAll(() => checkPool.close());
// Phase A and the check verify signatures on this thread too.
beforeAll(() => ledgerEd25519SignatureReady());

/**
 * Checks `txs` in the submit check workers as a peer's bare txs, admits the
 * ones they pass into a fresh pending pool in order, and takes every one as
 * the tx-queue processor does. The refused txs come back with their bodies.
 */
const throughIngress = async (txs: readonly Buffer[]) => {
  const outcomes = await checkPool.checkTransactions(
    txs.map((tx) => Buffer.from(tx)),
  );
  const refused = new Map<string, unknown>();
  const passed = outcomes.flatMap((outcome, index) => {
    if (outcome.kind !== "checked")
      throw new Error(`no verdict: ${JSON.stringify(outcome)}`);
    if (outcome.check.ok) return [outcome.check.normalized];
    refused.set(txs[index]!.toString("hex"), outcome.check.body);
    return [];
  });
  const pool = makePendingPool({
    maxTxs: 1_024,
    maxBytes: 1 << 30,
    retryBaseMs: 100,
    retryMaxMs: 400,
  });
  const admitted = pool.admit(
    passed.map((checked) => ({
      txId: checked.txId,
      txIdHex: checked.txIdHex,
      txCbor: checked.txCanonicalCbor,
      txFullHash: checked.txFullHash,
      spentOutRefs: checked.spentOutRefs,
      producedOutRefs: checked.producedOutRefs,
      material: checked.material,
    })),
    // A peer's txs are taken whatever inputs they spend.
    "peer",
    UNKNOWN_SPENDABLE_VIEW,
  );
  expect(admitted.every(Either.isRight)).toBe(true);
  return { refused, taken: pool.take(passed.length, Date.now()) };
};

/** The candidate the tx-queue processor reads from a taken tx. */
const candidateOf = (tx: PendingTx): PhaseAValidatedTx =>
  candidateOfEncodedMaterial(tx.material, {
    txCbor: tx.txCbor,
    arrivalSeq: BigInt(tx.seq),
    createdAt: new Date(tx.admittedAtMs),
  });

/** Phase A on the tx's original bytes, at its admission order and time. The
 * encoded candidate carries no vkey witnesses: Phase A alone reads them. */
const phaseAOf = (tx: PendingTx, bytes: Buffer): PhaseAValidatedTx => {
  const verdict = validatePhaseASingle(
    {
      txId: tx.txId,
      txCbor: bytes,
      arrivalSeq: BigInt(tx.seq),
      createdAt: new Date(tx.admittedAtMs),
    },
    {
      expectedNetworkId: config.rules.expectedNetworkId,
      minFeeA: config.rules.minFeeA,
      minFeeB: config.rules.minFeeB,
      concurrency: 1,
    },
  );
  if ("code" in verdict)
    throw new Error(`Phase A rejects an admitted tx: ${verdict.code}`);
  return { ...verdict, ledgerTx: { ...verdict.ledgerTx, vkeyWitnesses: [] } };
};

const nativeScript = nativeScriptWitness({ type: "all", scripts: [] });
const nativePolicy = Buffer.from(hashScriptWitness(nativeScript), "hex");
const plutusScript = plutusV3ScriptWitness(alwaysSucceedsScriptBytes);
const plutusPolicy = Buffer.from(hashScriptWitness(plutusScript), "hex");
const assetName = Buffer.from("cafe", "hex");
const carrying = (policy: Buffer, quantity: bigint) =>
  makeOutput(
    10n,
    undefined,
    new Map([
      [
        policy.toString("hex"),
        new Map([[assetName.toString("hex"), quantity]]),
      ],
    ]),
  );
const minting = (policy: Buffer, quantity: bigint) =>
  makeMintPreimageCbor(new Map([[policy, new Map([[assetName, quantity]])]]));

const corpus = {
  "an ADA-only transfer": makeNativeTx({
    spendInputs: [outRefFromByte(0x41)],
    outputs: [makeOutput(4n), makeOutput(6n)],
  }),
  "native assets": makeNativeTx({
    spendInputs: [outRefFromByte(0x42), outRefFromByte(0x43)],
    outputs: [carrying(Buffer.alloc(28, 0x07), 3n), makeOutput(5n)],
  }),
  "an inline datum": makeNativeTx({
    spendInputs: [outRefFromByte(0x44)],
    outputs: [
      encodeMidgardTxOutput({
        address: TEST_ADDRESS_BYTES,
        value: { lovelace: 10n, assets: new Map() },
        datum: { kind: "inline", cbor: Buffer.from("d8799f182aff", "hex") },
      }),
    ],
  }),
  "a reference script and a reference input": makeNativeTx({
    spendInputs: [outRefFromByte(0x45)],
    referenceInputs: [outRefFromByte(0x46)],
    outputs: [
      encodeMidgardTxOutput({
        address: TEST_ADDRESS_BYTES,
        value: { lovelace: 10n, assets: new Map() },
        script_ref: nativeScript,
      }),
    ],
  }),
  "a native-script witness": makeNativeTx({
    spendInputs: [outRefFromByte(0x47)],
    scriptWitnesses: [nativeScript],
  }),
  "a Plutus witness with a spend redeemer": makeNativeTx({
    spendInputs: [outRefFromByte(0x48)],
    scriptWitnesses: [plutusScript],
    redeemerTxWitsPreimageCbor: makeRedeemersCbor([
      { tag: MidgardRedeemerTag.Spend, index: 0n },
    ]),
    scriptLanguages: ["PlutusV3"],
  }),
  "a native-script mint": makeNativeTx({
    spendInputs: [outRefFromByte(0x49)],
    scriptWitnesses: [nativeScript],
    mintPreimageCbor: minting(nativePolicy, 5n),
    outputs: [carrying(nativePolicy, 5n)],
  }),
  "a Plutus mint with a mint redeemer": makeNativeTx({
    spendInputs: [outRefFromByte(0x4a)],
    scriptWitnesses: [plutusScript],
    redeemerTxWitsPreimageCbor: makeRedeemersCbor([
      { tag: MidgardRedeemerTag.Mint, index: 0n },
    ]),
    scriptLanguages: ["PlutusV3"],
    mintPreimageCbor: minting(plutusPolicy, 2n),
    outputs: [carrying(plutusPolicy, 2n)],
  }),
  "a required signer and a validity start": makeNativeTx({
    spendInputs: [outRefFromByte(0x4b)],
    requiredSignerItems: [Buffer.from(TEST_SIGNER_HASH, "hex")],
    validityIntervalStart: 1n,
  }),
};

describe("a checked tx's Phase A candidate", () => {
  it("reads back at the queue as Phase A on the same bytes, order and time", async () => {
    const txs = Object.values(corpus).map((fixture) => fixture.txCbor);
    const { refused, taken } = await throughIngress(txs);
    expect(Object.fromEntries(refused)).toEqual({});
    // Taken in admission order, every tx once.
    expect(taken.map((tx) => tx.txIdHex)).toEqual(
      Object.values(corpus).map((fixture) => fixture.txId.toString("hex")),
    );
    taken.forEach((tx, index) => {
      expect(candidateOf(tx)).toStrictEqual(phaseAOf(tx, txs[index]!));
      // The root value taken from the checked decode is the one its bytes give.
      expect(decodeCommitMaterial(tx.material)?.rootValue).toEqual(
        encodeTransactionRootValue(txs[index]!),
      );
    });
  });

  it("gets Phase B's verdict and state patch on the adversarial corpus that Phase A's own candidates get", async () => {
    const adversarial = buildAdversarialCorpus();
    const txs = adversarial.queued.map((queued) => queued.txCbor);
    const { refused, taken } = await throughIngress(txs);
    // Ingress refuses the bad signature and the long-expired tx.
    expect(
      [...refused.values()].map((body) => (body as { error: string }).error),
    ).toEqual([
      RejectCodes.ValidityIntervalMismatch,
      RejectCodes.InvalidSignature,
    ]);
    const phaseB = (candidates: readonly PhaseAValidatedTx[]) =>
      Effect.runPromise(
        runPhaseBValidationWithPatch(
          injectDefensiveCycle(candidates, adversarial.cycleTxIds),
          adversarial.preState,
          {
            l1SlotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
            nowCardanoSlotNo: 0n,
            bucketConcurrency: 2,
            enforceScriptBudget: true,
          },
        ),
      );
    const byId = new Map(
      adversarial.queued.map((queued) => [
        queued.txId.toString("hex"),
        queued.txCbor,
      ]),
    );
    const decoded = taken.map(candidateOf);
    const reference = taken.map((tx) => phaseAOf(tx, byId.get(tx.txIdHex)!));
    const verdict = normalizeVerdict(
      { accepted: decoded, rejected: [] },
      await phaseB(decoded),
    );
    expect(verdict).toStrictEqual(
      normalizeVerdict(
        { accepted: reference, rejected: [] },
        await phaseB(reference),
      ),
    );
    // The corpus still reaches both of Phase B's verdicts.
    expect(verdict.rejected.length).toBeGreaterThan(0);
    expect(verdict.acceptedTxIds.length).toBeGreaterThan(0);
  });

  it("leaves a plain one-input, two-output transfer within the pending pool's per-tx byte budget", () => {
    const { txCbor } = buildLoadTxShape({ inputCount: 1, outputCount: 2 });
    const check = checkSubmittedTransaction(
      txCbor,
      config.maxSubmitTxCborBytes,
      config.rules,
      Date.now(),
    );
    if (!check.ok) throw new Error(JSON.stringify(check.body));
    const { normalized } = check;
    // The default byte bound gives each tx of the default tx bound this much
    // for its bytes and its commit material together.
    const perTx = DEFAULT_PENDING_POOL_MAX_BYTES / DEFAULT_PENDING_POOL_MAX_TXS;
    expect(
      normalized.txCanonicalCbor.length + normalized.material.length,
    ).toBeLessThanOrEqual(perTx);
  });
});
