import { MIDGARD_CONSENSUS_PROFILE } from "@al-ft/midgard-core/consensus-profile";
import type * as SDKCore from "@al-ft/midgard-sdk/core";
import * as SDK from "@al-ft/midgard-sdk/da";

import {
  DepositsDB,
  ForcedTransactionsDB,
  WithdrawalsDB,
} from "../../src/database/index.js";
import { Columns as TxColumns } from "../../src/database/utils/tx.js";
import { encodeTransactionRootValue } from "../../src/mpf/ledger-hydration.js";
import type { DaPayloadBlockContent } from "../../src/workers/commit-block-header/submission.assert-pre-submit-da-payload-size.js";

const entry = (key: Uint8Array, value: Uint8Array): SDK.DaPayloadEntry => [
  Buffer.from(key).toString("hex"),
  Buffer.from(value).toString("hex"),
];

/** The DaPayloadV1 of a block with this content under `header`, entry by
 * entry: what the node's size accounting is checked against. */
export const daPayloadOf = ({
  headerHash,
  header,
  includedDepositEntries,
  includedForcedTransactionEntries,
  includedWithdrawalEntries,
  processedMempoolTxs,
  transitionTraceMembers,
  eventToStepMembers,
  validationTraceMembers,
}: DaPayloadBlockContent & {
  readonly headerHash: string;
  readonly header: SDKCore.Header;
}): SDK.DaPayload => ({
  version: SDK.DA_PAYLOAD_VERSION,
  block_body: {
    header_hash: headerHash,
    header,
    withdrawals: includedWithdrawalEntries.map((row) =>
      entry(
        row[WithdrawalsDB.Columns.ID],
        row[WithdrawalsDB.Columns.SETTLEMENT_EVENT_INFO]!,
      ),
    ),
    forced_transactions: includedForcedTransactionEntries.map((row) =>
      entry(
        row[ForcedTransactionsDB.Columns.TX_ORDER_ID],
        row[ForcedTransactionsDB.Columns.FORCED_INCLUSION_VALUE],
      ),
    ),
    transactions: processedMempoolTxs.map((row) =>
      entry(
        row[TxColumns.TX_ID],
        encodeTransactionRootValue(
          row[TxColumns.TX],
          MIDGARD_CONSENSUS_PROFILE,
        ),
      ),
    ),
    transaction_preimages: processedMempoolTxs.map((row) =>
      entry(row[TxColumns.TX_ID], row[TxColumns.TX]),
    ),
    forced_transaction_preimages: includedForcedTransactionEntries.map((row) =>
      entry(
        row[ForcedTransactionsDB.Columns.TX_ORDER_ID],
        row[ForcedTransactionsDB.Columns.NATIVE_TX_CBOR],
      ),
    ),
    deposits: includedDepositEntries.map((row) =>
      entry(row[DepositsDB.Columns.ID], row[DepositsDB.Columns.INFO]),
    ),
    transition_trace: transitionTraceMembers.map((member) =>
      entry(member.keyCbor, member.valueCbor),
    ),
    event_to_step: eventToStepMembers.map((member) =>
      entry(member.keyCbor, member.valueCbor),
    ),
    validation_traces: validationTraceMembers.map((member) =>
      entry(member.keyCbor, member.valueCbor),
    ),
    validation_trace_witnesses: [],
    counts: {
      withdrawalCount: header.withdrawalCount,
      forcedTransactionCount: header.forcedTransactionCount,
      l2TransactionCount: header.l2TransactionCount,
      depositCount: header.depositCount,
      totalEventCount: header.totalEventCount,
      transitionStepCount: header.transitionStepCount,
      validationTraceCount: header.validationTraceCount,
    },
  },
});
