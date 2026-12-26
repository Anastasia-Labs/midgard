import type { Address } from "@lucid-evolution/lucid";

export enum LedgerColumns {
  TX_ID = "tx_id",
  OUTREF = "outref",
  OUTPUT = "output",
  ADDRESS = "address",
}

export type LedgerEntry = {
  [LedgerColumns.TX_ID]: Buffer;
  [LedgerColumns.OUTREF]: Buffer;
  [LedgerColumns.OUTPUT]: Buffer;
  [LedgerColumns.ADDRESS]: Address;
};

export type ProcessedTx = {
  txId: Buffer;
  txCbor: Buffer;
  spent: Buffer[];
  produced: LedgerEntry[];
};
