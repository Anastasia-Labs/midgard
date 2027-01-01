/**
 * Rewriting an emulator's chain in place, for tests that model L1 dropping a
 * pending transaction (`dropPendingEmulatorTransaction`).
 */
import type { Emulator } from "@lucid-evolution/lucid";
import { expect } from "vitest";

type EmulatorLedger = Record<
  string,
  { utxo: { txHash: string }; spent: boolean }
>;

type EmulatorChain = {
  ledger: EmulatorLedger;
  mempool: EmulatorLedger;
  transactionHistory: Record<string, { status: string }>;
};

const chainOf = (emulator: Emulator) => emulator as unknown as EmulatorChain;

/** Drop the only pending transaction from the emulator: its outputs leave the
 * mempool and the ledger inputs it marked spent are unspent again. Between
 * blocks, every spent ledger entry belongs to a pending transaction. */
export const dropPendingEmulatorTransaction = (
  emulator: Emulator,
  txHash: string,
) => {
  const state = chainOf(emulator);
  const pending = Object.entries(state.transactionHistory).filter(
    ([, status]) => status.status === "pending",
  );
  expect(pending.map(([hash]) => hash)).toEqual([txHash]);
  for (const [outRef, entry] of Object.entries(state.mempool)) {
    expect(entry.utxo.txHash).toBe(txHash);
    delete state.mempool[outRef];
  }
  for (const entry of Object.values(state.ledger)) entry.spent = false;
  delete state.transactionHistory[txHash];
};
