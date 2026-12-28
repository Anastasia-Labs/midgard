import { headerEventCount } from "@al-ft/midgard-sdk/core";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import * as SDKFraudProof from "@al-ft/midgard-sdk/fraud-proof";
import {
  type DaBlock,
  type DaBlockEntry,
  daBlockEnvelope,
} from "@al-ft/midgard-sdk/test-support/da-block-bytes";
import { h28, h32 } from "@al-ft/midgard-test-support/hex";
import { Data } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { countedEntriesRoot } from "./canonical-block-evidence-fixture.js";

const PLACEHOLDER_WITHDRAWAL_ID: SDK.OutputReference = {
  transactionId: h32(0xd5),
  outputIndex: 0n,
};

/** Committed with an invalid-signature verdict, so it leaves the ledger as is. */
const PLACEHOLDER_WITHDRAWAL_INFO: SDK.WithdrawalInfo = {
  body: {
    l2_outref: PLACEHOLDER_WITHDRAWAL_ID,
    l2_owner: h28(0xd6),
    l2_value: new Map([["", new Map([["", 2_000_000n]])]]),
    l1_address: {
      paymentCredential: { PublicKeyCredential: [h28(0xd7)] },
      stakeCredential: null,
    },
    l1_datum: "NoDatum",
  },
  signature: [h32(0xd8), h32(0xd9) + h32(0xd9)],
  validity: "IncorrectWithdrawalSignature",
};

/**
 * `fixture` (a block with no events) carrying one placeholder withdrawal, so a
 * retained block that has no events of its own can be committed (a committed
 * block carries at least one event). Its single trace step spans the block's
 * ledger roots. Refuses a block that already carries events or steps.
 */
export const withPlaceholderWithdrawalBlock = async <
  Fixture extends {
    readonly block: DaBlock;
    readonly header: SDK.Header;
    readonly headerHash: string;
    readonly payloadEnvelopeCbor: Buffer;
    readonly view: SDKDa.DaBlockView;
  },
>(
  fixture: Fixture,
): Promise<Fixture> => {
  if (
    headerEventCount(fixture.header) !== 0n ||
    (fixture.block.transitionTrace ?? []).length !== 0
  )
    throw new Error("a placeholder withdrawal goes on a block with no events");
  const eventKey: SDK.EventKey = {
    WithdrawalEventKey: { withdrawal_id: PLACEHOLDER_WITHDRAWAL_ID },
  };
  const withdrawals: DaBlockEntry[] = [
    [
      Data.to(PLACEHOLDER_WITHDRAWAL_ID, SDK.OutputReference),
      SDKFraudProof.committedWithdrawalValueBytes(PLACEHOLDER_WITHDRAWAL_INFO),
    ],
  ];
  const eventToStep: DaBlockEntry[] = [
    [
      Data.to(eventKey, SDK.EventKey),
      Data.to({ step_index: 0n, phase: "Withdrawal" }, SDK.EventToStepValue),
    ],
  ];
  const transitionTrace: DaBlockEntry[] = [
    [
      Data.to(0n),
      Data.to(
        {
          schema_version: 1n,
          step_index: 0n,
          event_key: eventKey,
          phase: "Withdrawal",
          pre_utxos_root: fixture.header.prevUtxosRoot,
          post_utxos_root: fixture.header.utxosRoot,
          pre_fees_collected: 0n,
          post_fees_collected: 0n,
        },
        SDK.TransitionStep,
      ),
    ],
  ];
  const header: SDK.Header = {
    ...fixture.header,
    withdrawalCount: 1n,
    withdrawalsRoot: await countedEntriesRoot(
      SDK.ROOT_DOMAINS.withdrawals,
      withdrawals,
    ),
    eventToStepRoot: await countedEntriesRoot(
      SDK.ROOT_DOMAINS.eventToStep,
      eventToStep,
    ),
    transitionTraceRoot: await countedEntriesRoot(
      SDK.ROOT_DOMAINS.transitionTrace,
      transitionTrace,
    ),
  };
  const headerHash = await Effect.runPromise(SDK.hashBlockHeader(header));
  const block: DaBlock = {
    ...fixture.block,
    header,
    withdrawals,
    eventToStep,
    transitionTrace,
  };
  const payloadEnvelopeCbor = await daBlockEnvelope(block);
  return {
    ...fixture,
    block,
    header,
    headerHash,
    payloadEnvelopeCbor,
    view: await SDKDa.decodeDaBlockView(payloadEnvelopeCbor),
  };
};
