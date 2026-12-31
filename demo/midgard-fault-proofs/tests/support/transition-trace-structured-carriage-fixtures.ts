import type * as SDK from "@al-ft/midgard-sdk/core";
import { h28, h32 } from "@al-ft/midgard-test-support/hex";
import type { UTxO } from "@lucid-evolution/lucid";

import { makeHeader } from "./emulator/header-fixtures.js";

export const mkUtxo = (
  txByte: number,
  outputIndex: number,
  datum?: string,
): UTxO => ({
  txHash: h32(txByte),
  outputIndex,
  assets: { lovelace: 2_000_000n },
  address: "addr_test1materials",
  ...(datum === undefined ? {} : { datum }),
});

export const sampleHeader = makeHeader(h28(0xbb), 1_000);
export const sampleHeaderHash = h28(0xaa);
export const sampleProver = h28(0x55);
export const sampleId = { transactionId: h32(0x11), outputIndex: 0n };
export const sampleAddr: SDK.AddressData = {
  paymentCredential: { PublicKeyCredential: [h28(0x22)] },
  stakeCredential: null,
};

export const mkCtx = ({
  threadUtxo,
  outputUtxo,
  referenceInputs,
  fraudProofPolicyId,
}: {
  readonly threadUtxo: UTxO;
  readonly outputUtxo: UTxO;
  readonly referenceInputs: readonly UTxO[];
  readonly fraudProofPolicyId?: string;
}) =>
  ({
    ownPurpose: { tag: "spend", input: threadUtxo },
    inputs: [threadUtxo],
    outputs: [outputUtxo],
    referenceInputs,
    inputIndex: (u: UTxO) =>
      u.txHash === threadUtxo.txHash && u.outputIndex === threadUtxo.outputIndex
        ? 0n
        : undefined,
    referenceInputIndex: (u: UTxO) => {
      const idx = referenceInputs.findIndex(
        (r) => r.txHash === u.txHash && r.outputIndex === u.outputIndex,
      );
      return idx < 0 ? undefined : BigInt(idx);
    },
    redeemers:
      fraudProofPolicyId === undefined
        ? []
        : [{ tag: "mint", index: 1n, policyId: fraudProofPolicyId }],
  }) as never;
