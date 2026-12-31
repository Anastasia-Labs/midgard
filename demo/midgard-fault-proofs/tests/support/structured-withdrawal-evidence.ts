import type * as SDK from "@al-ft/midgard-sdk/core";

export const oversizedWithdrawalInfo = (
  outRef: SDK.OutputReference,
  saltByte: string,
): SDK.WithdrawalInfo => {
  const tokenAssets = new Map<string, Map<string, bigint>>(
    Array.from({ length: 100 }, (_, i) => [
      `${i.toString(16).padStart(4, "0")}${saltByte.repeat(26)}`,
      new Map([[i.toString(16).padStart(64, "0"), BigInt(i + 1)]]),
    ]),
  );
  const payoutDatumBytes = 12_000;
  return {
    body: {
      l2_outref: outRef,
      l2_owner: "21".repeat(28),
      l2_value: new Map([["", new Map([["", 100_000_000n]])], ...tokenAssets]),
      l1_address: {
        paymentCredential: { PublicKeyCredential: ["41".repeat(28)] },
        stakeCredential: null,
      },
      l1_datum: {
        InlineDatum: {
          data: Array.from(
            { length: Math.ceil(payoutDatumBytes / 64) },
            (_, i) => saltByte.repeat(Math.min(64, payoutDatumBytes - i * 64)),
          ),
        },
      },
    },
    signature: ["51".repeat(32), "61".repeat(64)],
    validity: "WithdrawalIsValid",
  };
};
