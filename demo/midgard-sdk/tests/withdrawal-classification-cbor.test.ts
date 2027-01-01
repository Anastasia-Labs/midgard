import { ledgerEd25519SignatureReady } from "@al-ft/midgard-core";
import {
  encodeMidgardSpendInputItem,
  encodeMidgardTxOutput,
  midgardAddressFromText,
} from "@al-ft/midgard-core/codec";
import {
  aikenSerialisedPlutusDataCborPreservingMapOrder,
  plutusConstrFieldCbor,
  replacePlutusConstrFieldCbor,
} from "@al-ft/midgard-core/plutus-data-cbor";
import { CML, Data, walletFromSeed } from "@lucid-evolution/lucid";
import { Effect } from "effect";
import { beforeAll, describe, expect, it } from "vitest";

import { addressDataFromBech32, Value } from "../src/common.js";
import {
  WithdrawalBody,
  WithdrawalInfo,
  WithdrawalValidity,
} from "../src/ledger-state.js";
import {
  signWithdrawalBodyCbor,
  verifyWithdrawalSignature,
} from "../src/withdrawal-signature.js";
import {
  classifyWithdrawalFromLedger,
  withdrawalOrderOfEventInfo,
  withdrawalReservations,
} from "../src/withdrawal-validation.js";
import { signedWithdrawal } from "./support/signed-withdrawal.js";

// The ledger's Ed25519 check is libsodium's, which initialises
// asynchronously; production entry points await it, and so does this file.
beforeAll(() => ledgerEd25519SignatureReady());

const wallet = walletFromSeed(
  "test test test test test test test test test test test junk",
  { network: "Preprod" },
);
const key = CML.PrivateKey.from_bech32(wallet.paymentKey);
const owner = key.to_public().hash().to_hex();

const fixture = async () => {
  const value: Value = new Map([["", new Map([["", 7_000_000n]])]]);
  const body: WithdrawalBody = {
    l2_outref: { transactionId: "ab".repeat(32), outputIndex: 0n },
    l2_owner: owner,
    l2_value: value,
    l1_address: await Effect.runPromise(addressDataFromBech32(wallet.address)),
    l1_datum: { InlineDatum: { data: 0n } },
  };
  const bodyCbor = replacePlutusConstrFieldCbor(
    Data.to(body, WithdrawalBody),
    [4, 0],
    "a302c2410101d86682008002c2420001",
  );
  const signature = signWithdrawalBodyCbor(key, bodyCbor);
  const infoCbor = replacePlutusConstrFieldCbor(
    Data.to(
      { body, signature, validity: "IncorrectWithdrawalOwner" },
      WithdrawalInfo,
    ),
    [0],
    bodyCbor,
  );
  const ledgerOutput = encodeMidgardTxOutput({
    address: midgardAddressFromText(wallet.address),
    value: { lovelace: 7_000_000n, assets: new Map() },
  });
  return {
    signature,
    bodyCbor,
    input: {
      l2Owner: owner,
      l2ValueCbor: Data.to(value, Value),
      eventInfoCbor: infoCbor,
      ledgerOutRef: encodeMidgardSpendInputItem({
        txId: Buffer.from(body.l2_outref.transactionId, "hex"),
        outputIndex: 0,
      }),
      ledgerOutput,
    },
  };
};

describe("raw withdrawal classification", () => {
  it.each([false, true])(
    "preserves signed raw content when output is missing: %s",
    async (missing) => {
      const { input, bodyCbor, signature } = await fixture();
      // A decoded JS Map drops a pair and therefore cannot reproduce the signature.
      expect(
        verifyWithdrawalSignature(
          Data.from(bodyCbor, WithdrawalBody),
          signature,
          owner,
        ).valid,
      ).toBe(false);
      const result = await Effect.runPromise(
        classifyWithdrawalFromLedger({
          ...input,
          ledgerOutput: missing ? null : input.ledgerOutput,
        }),
      );
      const validity = missing
        ? "NonExistentWithdrawalUtxo"
        : "WithdrawalIsValid";
      expect(result.validity).toBe(validity);
      expect(result.shouldDeleteLedgerUtxo).toBe(!missing);
      const settlement = result.settlementEventInfo.toString("hex");
      expect(plutusConstrFieldCbor(settlement, [0])).toBe(
        aikenSerialisedPlutusDataCborPreservingMapOrder(bodyCbor),
      );
      expect(plutusConstrFieldCbor(settlement, [0, 4, 0])).toBe(
        "a3020101d879800201",
      );
      expect(plutusConstrFieldCbor(settlement, [1])).toBe(
        aikenSerialisedPlutusDataCborPreservingMapOrder(
          plutusConstrFieldCbor(input.eventInfoCbor, [1]),
        ),
      );
      expect(
        Data.from(plutusConstrFieldCbor(settlement, [2]), WithdrawalValidity),
      ).toBe(validity);
    },
  );

  it("refuses a changed raw map while retaining the attempted event content", async () => {
    const { input } = await fixture();
    const mutated = replacePlutusConstrFieldCbor(
      input.eventInfoCbor,
      [0, 4, 0],
      "a301d8798002010201",
    );
    const result = await Effect.runPromise(
      classifyWithdrawalFromLedger({ ...input, eventInfoCbor: mutated }),
    );
    expect(result.validity).toBe("IncorrectWithdrawalSignature");
    expect(result.shouldDeleteLedgerUtxo).toBe(false);
    expect(
      plutusConstrFieldCbor(
        result.settlementEventInfo.toString("hex"),
        [0, 4, 0],
      ),
    ).toBe("a301d8798002010201");
  });
});

describe("the outputs pending withdrawals reserve", () => {
  const pendingOf = ({ order }: ReturnType<typeof signedWithdrawal>) => ({
    order: withdrawalOrderOfEventInfo(order.eventInfoCbor),
  });
  const own = signedWithdrawal();
  const outRef = own.order.ledgerOutRef.toString("hex");

  it("reserves only an output an order would pay out", () => {
    // Signed by its author, but the output belongs to somebody else.
    const hostile = signedWithdrawal({ signer: 0x32, holder: 0x31 });
    const badSignature = {
      order: {
        ...own.order,
        eventInfoCbor: replacePlutusConstrFieldCbor(
          own.order.eventInfoCbor,
          [1],
          plutusConstrFieldCbor(hostile.order.eventInfoCbor, [1]),
        ),
      },
    };
    const refused = [pendingOf(hostile), badSignature, null];
    expect(withdrawalReservations(refused).reserves(outRef, own.output)).toBe(
      false,
    );
    const all = withdrawalReservations([...refused, pendingOf(own)]);
    expect(all.size).toBe(1);
    expect(all.reserves(outRef, own.output)).toBe(true);
    expect(all.reserves("00", own.output)).toBe(false);
    // An L1 rollback can put another output at the same outref.
    const others = signedWithdrawal({ holder: 0x32 }).output;
    expect(all.reserves(outRef, others)).toBe(true);
    const ownOnly = withdrawalReservations([pendingOf(own)]);
    expect(
      [own.output, others, own.output].map((output) =>
        ownOnly.reserves(outRef, output),
      ),
    ).toEqual([true, false, true]);
  });

  it("releases the output of an order that is no longer pending", () => {
    let pending = true;
    const reservations = withdrawalReservations(
      [pendingOf(own)],
      () => pending,
    );
    expect(reservations.reserves(outRef, own.output)).toBe(true);
    pending = false;
    expect(reservations.reserves(outRef, own.output)).toBe(false);
  });
});
