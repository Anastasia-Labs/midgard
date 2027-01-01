import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKFraudProof from "@al-ft/midgard-sdk/fraud-proof";
import { Data } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import {
  buildAuthenticatedRootFromEncodedEntries,
  type EncodedRootEntry,
} from "../../src/workers/commit-block-header/transition-roots.js";

const CHILD_WITHDRAWAL_ID: SDK.OutputReference = {
  transactionId: "d5".repeat(32),
  outputIndex: 0n,
};

/** Committed with an invalid-signature verdict, so it leaves the ledger as is. */
const CHILD_WITHDRAWAL_INFO: SDK.WithdrawalInfo = {
  body: {
    l2_outref: CHILD_WITHDRAWAL_ID,
    l2_owner: "d6".repeat(28),
    l2_value: new Map([["", new Map([["", 2_000_000n]])]]),
    l1_address: {
      paymentCredential: { PublicKeyCredential: ["d7".repeat(28)] },
      stakeCredential: null,
    },
    l1_datum: "NoDatum",
  },
  signature: ["d8".repeat(32), "d9".repeat(64)],
  validity: "IncorrectWithdrawalSignature",
};

/**
 * The child's one event, a placeholder withdrawal (a committed block carries
 * at least one event), whose single trace step keeps the ledger at
 * `utxosRoot`.
 */
export const signedIntentContinuationChild = (utxosRoot: string) => {
  const eventKey: SDK.EventKey = {
    WithdrawalEventKey: { withdrawal_id: CHILD_WITHDRAWAL_ID },
  };
  const withdrawal = {
    kind: "withdrawal",
    key: Buffer.from(Data.to(CHILD_WITHDRAWAL_ID, SDK.OutputReference), "hex"),
    value: Buffer.from(
      SDKFraudProof.committedWithdrawalValueBytes(CHILD_WITHDRAWAL_INFO),
      "hex",
    ),
  } as const;
  const step = {
    kind: "transitionStep",
    key: Buffer.from(Data.to(0n), "hex"),
    value: Buffer.from(
      Data.to(
        {
          schema_version: 1n,
          step_index: 0n,
          event_key: eventKey,
          phase: "Withdrawal",
          pre_utxos_root: utxosRoot,
          post_utxos_root: utxosRoot,
          pre_fees_collected: 0n,
          post_fees_collected: 0n,
        },
        SDK.TransitionStep,
      ),
      "hex",
    ),
  } as const;
  const mapping = {
    kind: "eventToStep",
    key: Buffer.from(Data.to(eventKey, SDK.EventKey), "hex"),
    value: Buffer.from(
      Data.to({ step_index: 0n, phase: "Withdrawal" }, SDK.EventToStepValue),
      "hex",
    ),
  } as const;
  const rootOf = (domain: SDK.RootDomain, entry: EncodedRootEntry) =>
    buildAuthenticatedRootFromEncodedEntries(domain, [entry]).pipe(
      Effect.map(({ root }) => root),
    );
  return Effect.all({
    withdrawalsRoot: rootOf(SDK.ROOT_DOMAINS.withdrawals, withdrawal),
    transitionTraceRoot: rootOf(SDK.ROOT_DOMAINS.transitionTrace, step),
    eventToStepRoot: rootOf(SDK.ROOT_DOMAINS.eventToStep, mapping),
  }).pipe(
    Effect.map((roots) => ({ roots, daEntries: [withdrawal, step, mapping] })),
  );
};
