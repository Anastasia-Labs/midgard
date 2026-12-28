/**
 * Shared synthetic dispute, datum, and port fixtures for validation-trace
 * defender expiry holder tests (`award` and all one-step `resolution` holders).
 */
import {
  DEPLOYMENT_MEMBERS,
  deploymentMembersForFamily,
} from "@al-ft/midgard-core/deployment-manifest-identity";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import {
  applyDoubleCborEncoding,
  applySingleCborEncoding,
  CML,
  Constr,
  Data,
  type LucidEvolution,
  type Script,
  type UTxO,
  validatorToAddress,
  validatorToScriptHash,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";

import type {
  IntentJournalService,
  IntentPlan,
} from "../src/services/intent-journal.js";
import type {
  ValidationTraceDefensePort,
  ValidationTraceDefenseReferences,
  ValidationTraceDisputeContracts,
} from "../src/validation-trace-defense/deployment.js";

/** Builds the `SimOutput.assets` map holding 1 unit of `(policyId, assetNameHex)`. */
export const singleAsset = (
  policyId: string,
  assetNameHex: string,
): ReadonlyMap<string, ReadonlyMap<string, bigint>> =>
  new Map([[policyId, new Map([[assetNameHex, 1n]])]]);

export const NON_RESOLUTION_SPEND = new Set([
  "validationTraceDispute",
  "validationTraceDisputeSource",
  "validationTraceDisputeGame",
  "validationTraceDisputeBoundary",
  "validationTraceDisputeTimeout",
  "validationTraceDisputeAward",
  "validationTraceDisputeCase",
  "validationTraceDisputeBond",
  "validationTraceDisputeProofItem",
]);

/**
 * Distinct Flat UPLC 1.1.0 PlutusV3 script per `tag` (`0..65535`):
 * `(program 1.1.0 (lam ctx [(lam ignored (con unit ())) (con bytestring <tag>)]))`.
 * Always succeeds while giving every validator a unique script hash.
 */
export const makeDistinctAlwaysSucceedsScript = (tag: number): Script => {
  const tagHex = (tag & 0xffff).toString(16).padStart(4, "0");
  return {
    type: "PlutusV3",
    script: applyDoubleCborEncoding(`4d010100232499220102${tagHex}0001`),
  };
};

export const makeValidator = (tag: number) => {
  const script = makeDistinctAlwaysSucceedsScript(tag);
  const hash = validatorToScriptHash(script);
  return {
    spendingScriptCBOR: script.script,
    spendingScript: script,
    spendingScriptAddress: validatorToAddress("Custom", script),
    spendingScriptHash: hash,
    mintingScriptCBOR: script.script,
    mintingScript: script,
    policyId: hash,
    withdrawalScriptCBOR: script.script,
    withdrawalScript: script,
    withdrawalScriptHash: hash,
  };
};

export const scriptAddrBytes = (scriptHash: string): Buffer =>
  Buffer.from(`71${scriptHash}`, "hex");

/** Strips single-CBOR byte-string header to raw PlutusV3 bytes for `SimChain.scriptRef`. */
export const scriptRawBytes = (script: Script): Buffer => {
  const single = Buffer.from(applySingleCborEncoding(script.script), "hex");
  const head = single[0]!;
  if (head <= 0x57) return single.subarray(1);
  if (head === 0x58) return single.subarray(2);
  return single.subarray(3);
};

/** Builds a full synthetic `ValidationTraceDisputeContracts` covering every spend member. */
export const buildSyntheticDispute = () => {
  const root: Record<string, unknown> = {};
  const byContract = new Map<string, ReturnType<typeof makeValidator>>();
  let nextTag = 1;
  const assignPath = (path: readonly string[], value: unknown) => {
    let cur = root;
    for (let i = 0; i < path.length - 1; i++) {
      const key = path[i]!;
      if (cur[key] === undefined)
        cur[key] = /^\d+$/u.test(path[i + 1]!) ? [] : {};
      cur = cur[key] as Record<string, unknown>;
    }
    cur[path[path.length - 1]!] = value;
  };
  for (const contract of deploymentMembersForFamily("validationTraceDispute")) {
    const member = DEPLOYMENT_MEMBERS[contract];
    if (
      member.purpose !== "spend" &&
      contract !== "validationTraceDisputeCaseConfigMint" &&
      contract !== "validationTraceDisputeThreadExpiryWithdraw"
    )
      continue;
    const validator = makeValidator(nextTag++);
    byContract.set(contract, validator);
    for (const path of member.familyPaths) assignPath(path, validator);
  }
  return {
    dispute: root as unknown as ValidationTraceDisputeContracts,
    byContract,
  };
};

export const makeStepDatumHex = (
  prover: string,
  dataOpt: Data,
  header: SDKDa.ThreadExpiryHeader,
): string =>
  Data.to(
    new Constr(0, [
      prover,
      dataOpt,
      new Constr(0, [
        header.started_at,
        header.defender_vkh,
        header.thread_expiry_v1,
      ]),
    ]),
  );

export const makeCaseDatumHex = (prover: string, startedAt: bigint): string =>
  Data.to(
    {
      version: 1n,
      block_header_hash: "aa".repeat(28),
      event_key: {
        WithdrawalEventKey: {
          withdrawal_id: { transactionId: "bb".repeat(32), outputIndex: 0n },
        },
      },
      challenger_root: "cc".repeat(32),
      step_count: 10n,
      challenger_terminal_hash: "dd".repeat(32),
      bounty_claimant: prover,
      agreed_initial_hash: "ee".repeat(32),
      started_at: startedAt,
      open_threads: 1n,
      defenders_root: "00".repeat(32),
      defender_won: false,
      neither_claim_valid: false,
    },
    SDKDa.Case,
  );

export const makeBoundaryThreadDatumHex = (
  prover: string,
  caseId: string,
  header: SDKDa.ThreadExpiryHeader,
): string =>
  Data.to(
    {
      fraud_prover: prover,
      data: {
        header: {
          started_at: header.started_at,
          defender_vkh: header.defender_vkh,
        },
        version: 1n,
        case_id: caseId,
        challenger_root: "cc".repeat(32),
        defender_root: "dd".repeat(32),
        step_count: 10n,
        low_index: 4n,
        high_index: 5n,
        agreed_low_hash: "11".repeat(32),
        defender_high_hash: "22".repeat(32),
        challenger_high_hash: "33".repeat(32),
        round: 3n,
        turn_started_at: header.started_at + 1_000n,
        defender_clock_ms: 60_000n,
        challenger_clock_ms: 60_000n,
        turn: "ReadyForOneStep",
      },
      expiry_header: header,
    },
    SDKDa.CaseThreadDatum,
  );

export const makeRefUtxo = (
  txFill: number,
  index: number,
  address: string,
  script: Script,
): UTxO => ({
  txHash: txFill.toString(16).padStart(2, "0").repeat(32),
  outputIndex: index,
  address,
  assets: { lovelace: 5_000_000n },
  scriptRef: script,
});

export const inspectExpiryTx = (cbor: Buffer) => {
  const tx = CML.Transaction.from_cbor_bytes(cbor);
  const refs = tx.body().reference_inputs()!;
  const refOutRefs = Array.from({ length: refs.len() }, (_, i) => {
    const r = refs.get(i);
    return `${r.transaction_id().to_hex()}#${r.index().toString()}`;
  });
  const redeemers = tx.witness_set().redeemers()!.to_flat_format();
  const spendRedeemer = Array.from({ length: redeemers.len() }, (_, i) =>
    redeemers.get(i),
  ).find((r) => r.tag() === CML.RedeemerTag.Spend);
  return {
    refOutRefs,
    spendRedeemerHex: spendRedeemer!.data().to_cbor_hex(),
  };
};

export const makeRecordingJournal = () => {
  const submitted: { key: string; cbor: Buffer }[] = [];
  const journal: IntentJournalService = {
    openPlan: Effect.succeed({ kind: "none" } as unknown as IntentPlan),
    record: (intent, signedTxCbor) =>
      Effect.sync(() => {
        submitted.push({
          key: intent.workflowKey,
          cbor: Buffer.from(signedTxCbor, "hex"),
        });
        return { kind: "recorded" } as const;
      }),
    liveIntents: () => Effect.succeed([]),
    walletView: (lucid, address) =>
      Effect.tryPromise(() => lucid.utxosAt(address)).pipe(
        Effect.map((utxos) => ({
          address,
          source: "provider" as const,
          utxos,
          predictedBy: new Map<string, string>(),
          held: new Set<string>(),
        })),
        Effect.orDie,
      ),
    holds: () => [],
    handOff: () => [],
    adopt: () => undefined,
    refresh: () => Effect.void,
  };
  const plan = {
    kind: "plan",
    view: {
      generation: 1,
      point: { slot: 0, hash: Buffer.alloc(32) },
      height: 0,
    },
  } as unknown as IntentPlan;
  return { submitted, journal, plan };
};

export const makeSyntheticDefensePort = (input: {
  lucid: LucidEvolution;
  dispute: ValidationTraceDisputeContracts;
  ourVkh: string;
  baseAddress: string;
  pocketAddress: string;
  references: ValidationTraceDefenseReferences;
}): ValidationTraceDefensePort => ({
  ...input,
  network: "Custom",
  activeOperatorsPolicyId: "88".repeat(28),
  hubOraclePolicyId: "99".repeat(28),
  stateQueuePolicyId: "aa".repeat(28),
  protocolParamsPolicyId: "ee".repeat(28),
  l1SlotConfig: { zeroTime: 0, zeroSlot: 0, slotLength: 1000 },
  references: Effect.succeed(input.references),
  lease: { ttlMs: 60_000, renewIntervalMs: 10_000 },
  tickMs: 1_000,
  pollMs: 25,
  cache: new Map(),
  ledgers: { retainedLedger: () => Effect.die("unused") },
});
