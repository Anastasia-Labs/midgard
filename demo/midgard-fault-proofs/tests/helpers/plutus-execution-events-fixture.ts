/** One committed block of accepted normal transactions, each spending its
 * own deposit-derived script output: the operator commits them all and
 * applies their ledger effects in order, and every root is computed from the
 * actual outputs unless a step's post-state root is replaced. Each spend runs
 * its own PlutusV3 script, failing or passing. */
import { encodeMidgardSpendInputItem } from "@al-ft/midgard-core";
import { makeOutput } from "@al-ft/midgard-validation/tests/validation-fixtures";

import { type LedgerEntry } from "../../src/ledger-at.js";
import { oracleLedgerRoot } from "../support/ledger-root-oracle.js";
import { fixtureTransactionFromCanonicalCbor } from "./canonical-block-evidence-fixture.js";
import { committedL2BlockFixture } from "./committed-l2-block-fixture.js";
import {
  depositSeed,
  scenarioTransaction,
  scriptCredential,
  SEED_LOVELACE,
} from "./plutus-execution-block-fixture.js";

/** A failing or passing spend, or a passing one that also requires a
 * signer that does not sign. */
export type EventSpend = "failing" | "passing" | "unsigned_required_signer";

/** The deposit seed byte of the block's `index`th spend. */
const seedByte = (index: number): number => 0x61 + 3 * index;

/** A root no ledger of the block opens. */
export const FOREIGN_UTXOS_ROOT = "ab".repeat(32);

/**
 * `spends` in the order the block applies them. `predecessorFiller` joins
 * the previous ledger untouched; `foreignPostRootAt` names a step whose
 * committed post-state root (and so the next step's pre-state root) is
 * `FOREIGN_UTXOS_ROOT` rather than the root of its actual ledger.
 */
export const plutusExecutionEventsBlockFixture = async (
  spends: readonly EventSpend[],
  {
    predecessorFiller = [],
    foreignPostRootAt,
  }: {
    readonly predecessorFiller?: readonly LedgerEntry[];
    readonly foreignPostRootAt?: number;
  } = {},
) => {
  const seeds = spends.map((spend, index) =>
    depositSeed(seedByte(index), scriptCredential(spend)),
  );
  const txs = spends.map((spend, index) => {
    const native = scenarioTransaction(spend, seeds[index]!);
    return fixtureTransactionFromCanonicalCbor({
      txId: native.txId.toString("hex"),
      canonicalCbor: native.txCbor,
    });
  });
  const predecessorEntries: readonly LedgerEntry[] = [
    ...seeds,
    ...predecessorFiller,
  ];
  // The ledger after each event: its seed spent, its output created.
  const after: LedgerEntry[][] = [];
  let ledger: LedgerEntry[] = [...predecessorEntries];
  for (const [index, tx] of txs.entries()) {
    ledger = [
      ...ledger.filter((entry) => !entry.outRef.equals(seeds[index]!.outRef)),
      {
        outRef: encodeMidgardSpendInputItem({
          txId: Buffer.from(tx.txId, "hex"),
          outputIndex: 0,
        }),
        output: makeOutput(SEED_LOVELACE),
      },
    ];
    after.push(ledger);
  }
  const prevUtxosRoot = await oracleLedgerRoot(predecessorEntries);
  const roots = [prevUtxosRoot];
  for (const [index, entries] of after.entries())
    roots.push(
      index === foreignPostRootAt
        ? FOREIGN_UTXOS_ROOT
        : await oracleLedgerRoot(entries),
    );
  return {
    ...(await committedL2BlockFixture({
      predecessorEntries,
      txs,
      steps: txs.map((_, index) => ({
        pre: roots[index]!,
        post: roots[index + 1]!,
      })),
    })),
    txs,
  };
};
