/**
 * L2 transaction admission under a fault of this node's Ed25519 verifier:
 * the check `/submit` and `/peer/txs` run answers 503, the sender's cue to
 * retry, and does not refuse the tx as an invalid signature, so the same tx
 * passes once the fault clears. With no fault, a wrong witness is still
 * refused as one.
 */
import { ledgerEd25519SignatureReady } from "@al-ft/midgard-core";
import { NAMED_NETWORK_L1_SLOT_CONFIGS } from "@al-ft/midgard-core/l1-slot-config";
import { makeNativeTx } from "@al-ft/midgard-validation/tests/validation-fixtures";
import { RejectCodes } from "@al-ft/midgard-validation/types";
import { afterEach, beforeAll, describe, expect, it, vi } from "vitest";

import {
  checkSubmittedTransaction,
  type SubmittedTxRules,
} from "../src/commands/http/transaction-admission.js";

const injected = vi.hoisted(() => ({ fault: undefined as Error | undefined }));

vi.mock(
  "../../midgard-core/node_modules/libsodium-wrappers-sumo",
  async (importOriginal) => {
    const actual = (await importOriginal<{ default: object }>()).default;
    return {
      default: new Proxy(actual, {
        get: (target, key, receiver) =>
          key === "crypto_sign_verify_detached" && injected.fault !== undefined
            ? () => {
                throw injected.fault;
              }
            : (Reflect.get(target, key, receiver) as unknown),
      }),
    };
  },
);

beforeAll(() => ledgerEd25519SignatureReady());

afterEach(() => {
  injected.fault = undefined;
});

const RULES: SubmittedTxRules = {
  expectedNetworkId: 0n,
  minFeeA: 0n,
  minFeeB: 0n,
  slotConfig: { ...NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod },
};

const check = (txCbor: Uint8Array) =>
  checkSubmittedTransaction(txCbor, 32_768, RULES, Date.now());

describe("L2 admission under a verifier fault", () => {
  it("answers 503 with the local fault, and a retry passes", () => {
    const { txCbor } = makeNativeTx();
    const fault = new Error("injected verifier fault during admission");
    injected.fault = fault;
    const refused = check(txCbor);
    expect(refused).toEqual({
      ok: false,
      status: 503,
      body: { error: "Signature verification is unavailable" },
      log: [expect.stringContaining(fault.message)],
    });

    injected.fault = undefined;
    expect(check(txCbor)).toMatchObject({ ok: true });
  });

  it("still refuses a wrong witness as an invalid signature", () => {
    const { txCbor } = makeNativeTx({ invalidVkeyWitness: true });
    expect(check(txCbor)).toMatchObject({
      ok: false,
      status: 400,
      body: { error: RejectCodes.InvalidSignature },
    });
  });
});
