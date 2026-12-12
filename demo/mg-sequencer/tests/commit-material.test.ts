import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";

import {
  decodeMidgardNativeTxFullFromCanonicalCbor,
  encodeCbor,
} from "@al-ft/midgard-core/codec";
import { MIDGARD_CONSENSUS_PROFILE } from "@al-ft/midgard-core/consensus-profile";
import { NAMED_NETWORK_L1_SLOT_CONFIGS } from "@al-ft/midgard-core/l1-slot-config";
import { encodeNativeMpfEventLog } from "@al-ft/midgard-mpf-native";
import * as SDK from "@al-ft/midgard-sdk/core";
import { encodeMidgardCekCardanoFlatProgram } from "@al-ft/midgard-validation/cek-program";
import { MidgardRedeemerTag } from "@al-ft/midgard-validation/midgard-redeemers";
import { validatePhaseASingle } from "@al-ft/midgard-validation/phase-a";
import {
  FUNDED_OUTPUT_LOVELACE,
  hashScriptWitness,
  makeNativeTx,
  makeOutput,
  makeProtectedScriptOutput,
  makeRedeemersCbor,
  outRefFromByte,
  plutusV3ScriptWitness,
} from "@al-ft/midgard-validation/tests/validation-fixtures";
import {
  Application,
  Lambda,
  UPLCConst,
  UPLCProgram,
  UPLCVar,
} from "@al-ft/midgard-validation/uplc";
import { CML, Data } from "@lucid-evolution/lucid";
import { Effect } from "effect";
import { Level } from "level";
import { afterAll, beforeAll, describe, expect, it } from "vitest";

import {
  DepositsDB,
  ForcedTransactionsDB,
  MempoolTxDeltasDB,
} from "../src/database/index.js";
import * as Ledger from "../src/database/utils/ledger.js";
import * as Tx from "../src/database/utils/tx.js";
import {
  admissionCertRulesKey,
  admissionRulesKey,
  buildAdmittedTxValidationCerts,
} from "../src/mpf/admission-validation-cert.js";
import {
  type CommitMaterial,
  decodeCommitMaterial,
  deriveCommitMaterial,
  encodeCommitMaterial,
} from "../src/mpf/commit-material.js";
import { readCommitTxDeltas } from "../src/mpf/commit-tx-deltas.js";
import { ledgerOutputToInsertBatchOp } from "../src/mpf/ledger-delta.js";
import { processMpfs } from "../src/mpf/process.process-mpfs.js";
import type { CommitStream } from "../src/mpf/process-config.js";
import { findSpentAndProducedUTxOs } from "../src/utils.js";
import { forcedProjectionEntry } from "./helpers/commit-da-frame-forced-projection.js";
import { insertDeposits, insertWithdrawals } from "./helpers/event-rows.js";
import { ledgerOf } from "./helpers/ledger-of.js";
import {
  nativeOwnerBinaryPath,
  nativeOwnerBinarySha256,
} from "./helpers/native-owner-binary.js";
import { createOwnerService } from "./helpers/native-owner-ledger.js";
import {
  makeMidgardTxOutput,
  makeOutRefCbor,
} from "./midgard-output-helpers.js";
import { buildNativeTx } from "./native-transaction-integration.build-native-tx.js";
import { at, order, run, U, V } from "./process-mpfs-withdrawal.fixture.js";
import { resetApplicationTables } from "./utils.js";

/**
 * A block built from transactions whose deltas carry commit material, their
 * Phase A candidates in it, is the block built from the same transactions
 * without it. Real Phase A/B over Postgres and the production native MPF
 * owner.
 */

const hex = (bytes: Uint8Array) => Buffer.from(bytes).toString("hex");
const slotConfig = NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod;

const signer = CML.PrivateKey.from_normal_bytes(Buffer.alloc(32, 0x17));
const signerAddress = CML.EnterpriseAddress.new(
  0,
  CML.Credential.new_pub_key(signer.to_public().hash()),
).to_address();
const keyOutput = (lovelace: bigint) =>
  Buffer.from(
    makeMidgardTxOutput(
      signerAddress,
      CML.Value.from_coin(lovelace),
    ).to_cbor_bytes(),
  );
const transfer = (spent: Buffer, outputs: readonly bigint[], valid = true) =>
  buildNativeTx({
    spendInputOutRefs: [spent],
    referenceInputOutRefs: [],
    outputCbors: outputs.map(keyOutput),
    witnessMode: valid ? "valid" : "invalid",
    witnessSignerPrivateKey: signer,
  });

/** A PlutusV3 spend of a script-locked output under an accepting program. */
const plutusScript = plutusV3ScriptWitness(
  encodeCbor(
    encodeMidgardCekCardanoFlatProgram(
      new UPLCProgram(
        [1, 1, 0],
        new Lambda(new Application(new Lambda(UPLCConst.unit), new UPLCVar(0))),
      ),
    ),
  ),
);
const plutusInput = outRefFromByte(0x1d);
const plutusSpend = makeNativeTx({
  spendInputs: [plutusInput],
  outputs: [
    makeOutput(
      FUNDED_OUTPUT_LOVELACE,
      Buffer.concat([Buffer.from([0x60]), Buffer.alloc(28, 0x4d)]),
    ),
  ],
  omitVkeyWitness: true,
  scriptWitnesses: [plutusScript],
  scriptLanguages: ["PlutusV3"],
  redeemerTxWitsPreimageCbor: makeRedeemersCbor([
    {
      tag: MidgardRedeemerTag.Spend,
      index: 0n,
      exUnits: [
        BigInt(
          MIDGARD_CONSENSUS_PROFILE.limits
            .minSupportedTransactionExecutionMemoryUnits,
        ),
        1_000_000_000n,
      ],
    },
  ]),
});

const funded = (byte: number): Ledger.MinimalEntry => ({
  [Ledger.Columns.OUTREF]: makeOutRefCbor(byte),
  [Ledger.Columns.OUTPUT]: keyOutput(10_000_000n),
});
const K = [0x31, 0x32, 0x33, 0x34, 0x35, 0x36].map(funded);
const BASE: readonly Ledger.MinimalEntry[] = [
  ...K,
  {
    [Ledger.Columns.OUTREF]: plutusInput,
    [Ledger.Columns.OUTPUT]: makeProtectedScriptOutput(
      hashScriptWitness(plutusScript),
      FUNDED_OUTPUT_LOVELACE,
    ),
  },
  U,
  V,
];
const outRef = (k: number) => K[k]![Ledger.Columns.OUTREF];

const depositId = Buffer.from(
  Data.to(
    { transactionId: "d7".repeat(32), outputIndex: 0n },
    SDK.OutputReference,
  ),
  "hex",
);
const DEPOSIT: DepositsDB.Entry = {
  [DepositsDB.Columns.ID]: depositId,
  [DepositsDB.Columns.INFO]: Buffer.alloc(32, 0xd1),
  [DepositsDB.Columns.INCLUSION_TIME]: at(2),
  [DepositsDB.Columns.DEPOSIT_L1_TX_HASH]: Buffer.alloc(32, 0xd7),
  [DepositsDB.Columns.LEDGER_TX_ID]: Buffer.alloc(32, 0xd8),
  [DepositsDB.Columns.LEDGER_OUTPUT]: keyOutput(5_000_000n),
  [DepositsDB.Columns.LEDGER_ADDRESS]: signerAddress.to_bech32(),
  [DepositsDB.Columns.PROJECTED_HEADER_HASH]: null,
  [DepositsDB.Columns.STATUS]: DepositsDB.Status.Awaiting,
};

type Signed = { readonly txId: Buffer; readonly txCbor: Buffer };
/** How a corpus row's delta carries material. */
type Carry = "material" | "none";

let native: Awaited<ReturnType<typeof createOwnerService>>;
let baseRoot: string;
let directory: string;

beforeAll(async () => {
  directory = await mkdtemp(join(tmpdir(), "midgard-commit-material-"));
  const levelPath = join(directory, "ledger");
  const seed = new Level<string, unknown>(levelPath, { valueEncoding: "json" });
  await seed.open();
  await seed.put("__root__", SDK.EMPTY_MERKLE_TREE_ROOT);
  await seed.close();
  native = await createOwnerService(levelPath, {
    binaryPath: nativeOwnerBinaryPath,
    binarySha256: nativeOwnerBinarySha256(),
  });
  const handle = await native.fork(SDK.EMPTY_MERKLE_TREE_ROOT);
  const initialized = await native.applyEvents(
    handle,
    encodeNativeMpfEventLog(SDK.EMPTY_MERKLE_TREE_ROOT, [
      BASE.map((row) =>
        ledgerOutputToInsertBatchOp({
          outRef: row[Ledger.Columns.OUTREF],
          outputCbor: row[Ledger.Columns.OUTPUT],
        }),
      ),
    ]),
  );
  await native.promote(handle);
  baseRoot = initialized.candidateRoot;
}, 120_000);

afterAll(async () => {
  await native.close();
  await rm(directory, { recursive: true, force: true });
});

const RULES = { expectedNetworkId: 0n, minFeeA: 0n, minFeeB: 0n };

/** The Phase A candidate the submit check makes of `tx`. */
const checked = (tx: Signed) => {
  const verdict = validatePhaseASingle(
    { ...tx, arrivalSeq: 0n, createdAt: at(5) },
    RULES,
  );
  if ("code" in verdict)
    throw new Error(`Phase A rejects ${hex(tx.txId)}: ${verdict.code}`);
  return verdict;
};

/** The block `rows` build, every output in hex, with each row's delta
 * stored as `carry` says and the first `certified` rows carrying the
 * certificate the accept step makes of them. */
const block = (
  rows: readonly { readonly tx: Signed; readonly carry: Carry }[],
  events: boolean,
  certified = 0,
  stream?: CommitStream,
) =>
  run(
    Effect.gen(function* () {
      yield* resetApplicationTables;
      if (events) {
        yield* insertDeposits([DEPOSIT]);
        yield* insertWithdrawals([yield* Effect.promise(() => order(0x5))]);
        yield* ForcedTransactionsDB.insertEntries([
          yield* forcedProjectionEntry(3, at(3)),
        ]);
      }
      const deltas = yield* Effect.forEach(rows, ({ tx, carry }) =>
        Effect.map(findSpentAndProducedUTxOs(tx.txCbor, tx.txId), (delta) => ({
          txId: tx.txId,
          ...delta,
          ...(carry === "none"
            ? {}
            : {
                material: encodeCommitMaterial(
                  deriveCommitMaterial(
                    checked(tx),
                    decodeMidgardNativeTxFullFromCanonicalCbor(tx.txCbor),
                  ),
                ),
              }),
        })),
      );
      yield* MempoolTxDeltasDB.upsertMany(deltas);
      const handle = yield* Effect.promise(() => native.fork(baseRoot));
      const candidates = rows.map(({ tx }) => ({
        [Tx.Columns.TX_ID]: tx.txId,
        [Tx.Columns.TX]: tx.txCbor,
        [Tx.Columns.TIMESTAMPTZ]: at(5),
      }));
      const txDeltas = yield* readCommitTxDeltas(candidates);
      const processed = yield* processMpfs(candidates, {
        stream,
        txDeltas,
        admittedValidationCerts: buildAdmittedTxValidationCerts(
          rows.slice(0, certified).map(({ tx }) => checked(tx)),
          admissionCertRulesKey(admissionRulesKey(RULES), slotConfig),
        ),
        currentBlockStartTime: at(0),
        fixedBlockEndTime: at(10),
        fixedBlockTime: at(10),
        baseLedger: yield* Effect.promise(() => ledgerOf(BASE)),
        nativeMpf: {
          client: {
            applyEvents: native.applyEvents.bind(native),
            fork: native.fork.bind(native),
            discard: native.discard.bind(native),
          },
          handle,
          ownerBinarySha256: nativeOwnerBinarySha256(),
        } as never,
        forcedValidation: {
          ...RULES,
          bucketConcurrency: 1,
          l1SlotConfig: slotConfig,
          slotForUnixTime: (ms: number) =>
            BigInt(
              Math.floor((ms - slotConfig.zeroTime) / slotConfig.slotLength) +
                slotConfig.zeroSlot,
            ),
        },
      });
      yield* Effect.promise(() => native.discard(handle));
      return {
        utxoRoot: processed.utxoRoot,
        txRoot: processed.txRoot,
        transitionTraceRoot: processed.transitionTraceRoot,
        eventToStepRoot: processed.eventToStepRoot,
        validationTracesRoot: processed.validationTracesRoot,
        transitionTraceMembers: processed.transitionTraceMembers,
        eventToStepMembers: processed.eventToStepMembers,
        validationTraceMembers: processed.validationTraceMembers,
        ledgerDelta: processed.ledgerDelta,
        included: processed.mempoolTxHashes.map(hex),
        rejected: processed.rejectedMempoolTxHashes.map(hex),
        events: [
          processed.includedDepositEntries.length,
          processed.includedWithdrawalEntries.length,
          processed.includedForcedTransactionEntries.length,
        ],
      };
    }),
  );

/** Builds `txs` once with no material and once per carriage, and expects one
 * block. */
const expectSameBlock = async (
  txs: readonly Signed[],
  carriages: readonly (readonly Carry[])[],
  events = false,
) => {
  const plain = await block(
    txs.map((tx) => ({ tx, carry: "none" })),
    events,
  );
  for (const carry of carriages)
    expect(
      await block(
        txs.map((tx, index) => ({ tx, carry: carry[index]! })),
        events,
      ),
    ).toEqual(plain);
  return plain;
};

const every = (carry: Carry, count: number): Carry[] =>
  Array.from({ length: count }, () => carry);

describe("commit material", () => {
  it("builds the same block from an in-block dependent pair", async () => {
    const parent = transfer(outRef(2), [10_000_000n]);
    const child = transfer(makeOutRefCbor(parent.txId, 0), [
      3_000_000n,
      7_000_000n,
    ]);
    const built = await expectSameBlock(
      [parent, child],
      [every("material", 2), ["material", "none"], ["none", "material"]],
    );
    expect(built.included).toEqual([hex(parent.txId), hex(child.txId)]);
  }, 180_000);

  it("builds the same block when a transaction is rejected at commit", async () => {
    const accepted = transfer(outRef(3), [10_000_000n]);
    // It passed Phase A, so it may carry material; its input does not exist.
    const unfunded = transfer(makeOutRefCbor(0x99), [10_000_000n]);
    const built = await expectSameBlock(
      [accepted, unfunded],
      [every("material", 2)],
    );
    expect(built.included).toEqual([hex(accepted.txId)]);
    expect(built.rejected).toEqual([hex(unfunded.txId)]);
  }, 180_000);

  it("builds the same block around a deposit, a withdrawal and a forced transaction", async () => {
    const txs = [transfer(outRef(4), [5_000_000n, 5_000_000n]), plutusSpend];
    const built = await expectSameBlock(txs, [every("material", 2)], true);
    expect(built.events).toEqual([1, 1, 1]);
    expect(built.included).toEqual(txs.map((tx) => hex(tx.txId)));
  }, 180_000);

  it("builds the same block from rows with and without material", async () => {
    const txs = [
      transfer(outRef(0), [10_000_000n]),
      // No material: Phase A rejects its signature.
      transfer(outRef(1), [10_000_000n], false),
      transfer(outRef(5), [2_000_000n, 8_000_000n]),
      plutusSpend,
    ];
    const built = await expectSameBlock(txs, [
      ["material", "none", "none", "material"],
      ["none", "none", "material", "none"],
    ]);
    expect(built.rejected).toEqual([hex(txs[1]!.txId)]);
  }, 180_000);

  it("builds the same block from transactions the accept step certified", async () => {
    const parent = transfer(outRef(2), [10_000_000n]);
    const child = transfer(makeOutRefCbor(parent.txId, 0), [
      3_000_000n,
      7_000_000n,
    ]);
    // In the order Phase B applies them: a block keeps certified
    // transactions in the order it was handed them.
    const txs = [parent, plutusSpend, child];
    const plain = await block(
      txs.map((tx) => ({ tx, carry: "none" })),
      true,
    );
    expect(plain.included).toEqual(txs.map((tx) => hex(tx.txId)));
    // Every transaction certified, then the first two, then the first.
    for (const certified of [3, 2, 1])
      for (const carry of ["material", "none"] as const)
        expect(
          await block(
            txs.map((tx) => ({ tx, carry })),
            true,
            certified,
          ),
        ).toEqual(plain);
  }, 180_000);

  it("streams a certified prefix once and excludes a rejected tail entry", async () => {
    const parent = transfer(outRef(2), [10_000_000n]);
    const invalid = transfer(outRef(1), [10_000_000n], false);
    const child = transfer(makeOutRefCbor(parent.txId, 0), [10_000_000n]);
    const batches: { ids: string[]; final: boolean }[] = [];
    const built = await block(
      [
        { tx: parent, carry: "material" },
        { tx: invalid, carry: "none" },
        { tx: child, carry: "none" },
      ],
      false,
      1,
      {
        selected: (rows, final) => {
          batches.push({
            ids: rows.map((row) => hex(row[Tx.Columns.TX_ID])),
            final,
          });
        },
        trace: () => undefined,
      },
    );
    expect(built.rejected).toEqual([hex(invalid.txId)]);
    expect(built.included).toEqual([hex(parent.txId), hex(child.txId)]);
    expect(batches).toEqual([
      { ids: [hex(parent.txId)], final: false },
      { ids: [hex(child.txId)], final: true },
    ]);
  }, 180_000);

  it("takes a certified transaction as validated", async () => {
    // Phase B rejects it for creating value; only its certificate includes it.
    const inflating = transfer(outRef(1), [20_000_000n]);
    const rows = [{ tx: inflating, carry: "material" as const }];
    expect((await block(rows, false)).rejected).toEqual([hex(inflating.txId)]);
    expect((await block(rows, false, 1)).included).toEqual([
      hex(inflating.txId),
    ]);
  }, 180_000);
});

describe("commit material bytes", () => {
  const material: CommitMaterial = {
    rootValue: Buffer.from("a1b2", "hex"),
    traceValue: Buffer.alloc(300, 7),
    candidate: Buffer.alloc(40, 9),
    leaves: [Buffer.from("c3", "hex"), Buffer.alloc(0)],
  };

  it("decodes what it encodes, with and without leaves", () => {
    expect(decodeCommitMaterial(encodeCommitMaterial(material))).toEqual(
      material,
    );
    const leafless = { ...material, leaves: [] };
    expect(decodeCommitMaterial(encodeCommitMaterial(leafless))).toEqual(
      leafless,
    );
  });
});
