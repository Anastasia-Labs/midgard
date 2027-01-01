import {
  type Assets,
  credentialToAddress,
  type UTxO,
} from "@lucid-evolution/lucid";

export const COINS_PER_BYTE = 4_310n;
export const TEST_RESERVE_ADDR = credentialToAddress("Preprod", {
  type: "Script",
  hash: "ab".repeat(28),
});

export const mkReserve = (index: number, assets: Assets): UTxO => ({
  txHash: "aa".repeat(32),
  outputIndex: index,
  address: TEST_RESERVE_ADDR,
  assets,
});
