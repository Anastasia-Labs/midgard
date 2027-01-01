import type { UTxO } from "@lucid-evolution/lucid";

import type { prepareFamilyHistory } from "./family-history.js";
import type { makeFaultProofEmulatorHarness } from "./harness.js";
import { insertHistoryFillerAfter } from "./history-pair.js";

/** Once `witness`'s Order leaves protection, submit a permissionless successor
 * insertion that spends it. */
export const churnHistoryPointer = async ({
  h,
  history,
  hub,
  kind,
  witness,
}: {
  readonly h: Awaited<ReturnType<typeof makeFaultProofEmulatorHarness>>;
  readonly history: Awaited<ReturnType<typeof prepareFamilyHistory>>;
  readonly hub: UTxO;
  readonly kind: Parameters<typeof insertHistoryFillerAfter>[1];
  readonly witness: Parameters<typeof insertHistoryFillerAfter>[2];
}) => {
  const targetTime = Number(witness.anchor.node.protected_until) + 61_000;
  if (h.emulator.now() < targetTime)
    h.emulator.awaitSlot(Math.ceil((targetTime - h.emulator.now()) / 1000));
  const churn = await insertHistoryFillerAfter(
    {
      applied: history.applied,
      scripts: history.scripts,
      lucid: h.proverLucid,
      hub,
      owner: h.proverSigner.paymentKeyHash,
      funding: async () =>
        (await h.proverLucid.wallet().getUtxos()).filter(
          (utxo) => utxo.datum == null && utxo.scriptRef == null,
        ),
      bounds: () => {
        const lower = h.emulator.now() - 60_000;
        const validTo = h.emulator.now() + 10_000;
        return {
          lower,
          validTo,
          protectedUntil:
            BigInt(validTo - 1) + history.recipes[0]!.protectionDurationMs,
        };
      },
    },
    kind,
    witness,
    "ff".repeat(32),
    [],
  );
  await history.submit(churn);
};
