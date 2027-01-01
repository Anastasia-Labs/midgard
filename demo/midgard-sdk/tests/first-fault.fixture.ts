import { encodeMidgardSpendInputItem } from "@al-ft/midgard-core";

import type { ResolutionFaultPosition } from "../src/fraud-proof/first-fault.js";
import { forcedVerdictSubject } from "../src/fraud-proof/proof-thread-substrate.js";
import type { RejectionReason } from "../src/rejection-reason.js";

export const subject = (rejectionReason: RejectionReason | null) =>
  forcedVerdictSubject({
    transactionId: "11".repeat(32),
    sourceKey: { transactionId: "77".repeat(32), outputIndex: 0n },
    rejectionReason,
  });
export const point = (
  sourceKind: bigint,
  inputIndex: bigint,
  outputIndex: number,
  subcheck = 0,
): ResolutionFaultPosition => ({
  sourceKind,
  inputIndex,
  subcheck,
  outRef: encodeMidgardSpendInputItem({
    txId: Buffer.alloc(32, 0x11),
    outputIndex,
  }),
});
