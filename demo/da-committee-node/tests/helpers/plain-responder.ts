import type * as SDK from "@al-ft/midgard-sdk/da";
import type { LucidEvolution, UTxO } from "@lucid-evolution/lucid";
import { vi } from "vitest";

/** A responder's wallet and clock, on 1 s slots from `zeroTime`. */
export const responderLucid = (zeroTime: number): LucidEvolution =>
  ({
    config: () => ({
      slotConfig: { zeroTime, zeroSlot: 0, slotLength: 1_000 },
      protocolParameters: { collateralPercentage: 150 },
    }),
    unixTimeToSlot: (ms: number) => Math.floor((ms - zeroTime) / 1_000),
    slotToUnixTime: (slot: number) => zeroTime + slot * 1_000,
    wallet: () => ({ address: async () => "addr_test1responder" }),
    utxosAt: async (): Promise<UTxO[]> => [
      {
        txHash: "77".repeat(32),
        outputIndex: 0,
        address: "addr_test1responder",
        assets: { lovelace: 50_000_000n },
      },
    ],
  }) as unknown as LucidEvolution;

export const responderDeployment = {
  parameters: {
    max_publication_fee_lovelace: 500_000n,
    max_settlement_fee_lovelace: 500_000n,
    max_close_fee_lovelace: 1_000_000n,
  },
} as unknown as SDK.DaAvailabilityDeployment;

/** The plain responder's operation context over `journal`. Its mocks are made
 * per call, since vitest's `mockReset` runs before each test. */
export const responderContext = (
  journal: SDK.DaAvailabilityOperationContext["journal"],
): SDK.DaAvailabilityOperationContext => ({
  actor: "44".repeat(28),
  hubOraclePolicyId: "55".repeat(28),
  stateQueuePolicyId: "66".repeat(28),
  journal,
  minimumConfirmationDepth: 10,
  transactionLimits: {
    maxTxSize: 16_384,
    maxTxExMem: 14_000_000n,
    maxTxExSteps: 10_000_000_000n,
    coinsPerUtxoByte: 4310n,
    feeCeilings: {},
  },
  assertActuationCurrent: vi.fn(async () => {}),
  observe: vi.fn(async () => ({ status: "unknown" as const, reason: "-" })),
  submit: vi.fn(async () => "00".repeat(32)),
});
