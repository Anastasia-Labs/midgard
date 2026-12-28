import {
  getProtocolParameters,
  resolveEventInclusionTime,
} from "@al-ft/midgard-sdk";
import {
  decodeProtocolParams,
  MidgardProtocolParams,
  protocolTreasuryAddressFromCredential,
} from "@al-ft/midgard-sdk/core";
import { Constr, Data, getAddressDetails } from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

describe("protocol parameters", () => {
  it("keeps the offchain event wait duration aligned with the onchain environment", () => {
    expect(getProtocolParameters("Preprod").event_wait_duration).toEqual(
      300_000,
    );
    expect(() => getProtocolParameters("Mainnet")).toThrow(
      /compiled deployment profile/u,
    );
    expect(resolveEventInclusionTime(1_000, "Preprod")).toEqual(300_999);
  });
});

it("reads the slot mapping at field 5, before treasury and operator permissions", () => {
  const key = "ab".repeat(28);
  const datum = (length: bigint) =>
    Data.to(
      new Constr(0, [
        key,
        new Constr(0, []),
        11n,
        17n,
        new Constr(1, []),
        new Constr(0, [5300n, 9n, length]),
        new Constr(1, [key]),
        new Constr(0, [[key]]),
      ]),
    );
  expect(Data.from(datum(250n), MidgardProtocolParams)).toMatchObject({
    protocol_treasury_credential: { ScriptCredential: [key] },
    operator_allow_list: [key],
  });
  expect(decodeProtocolParams(datum(250n))).toEqual({
    minFeeA: 11n,
    minFeeB: 17n,
    protocolTreasuryCredential: { ScriptCredential: [key] },
    operatorAllowList: [key],
    l1SlotConfig: { zeroTime: 5300, zeroSlot: 9, slotLength: 250 },
  });
  for (const length of [0n, -1n, 2n ** 64n])
    expect(() => decodeProtocolParams(datum(length))).toThrow();
});

it("builds an unstaked verification-key treasury", () => {
  const hash = "12".repeat(28);
  const address = protocolTreasuryAddressFromCredential("Preprod", {
    PublicKeyCredential: [hash],
  });
  expect(getAddressDetails(address)).toMatchObject({
    type: "Enterprise",
    paymentCredential: { type: "Key", hash },
  });
});
