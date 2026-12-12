import { MAX_COMMIT_BLOCKS } from "@al-ft/midgard-sdk/core";
import { Effect } from "effect";

import type { DaBlockStream } from "../da/da-thread.seal-client.js";
import { MempoolDB } from "../database/index.js";
import type { EntryWithTimeStamp } from "../database/utils/tx.js";
import { readCommitTxDeltas } from "../mpf/commit-tx-deltas.js";
import { processMpfs } from "../mpf/index.js";
import type { ProcessMpfsConfig } from "../mpf/process-config.js";
import type { NotifyCommitWorkerParent } from "./commit-block-header.commit-explicit-block-header-program.js";
import { commitDaSourceContributions } from "./commit-block-header.plan-additive-da.js";
import { verifyAdditiveCommitDaFrame } from "./commit-block-header.verify-additive-da.js";
import type { CommitContinuation } from "./commit-block-header/submission.tx-backed-input.js";
import { selectAdditiveCommitFrame } from "./utils/commit-block-planner.additive-frame.js";
import type { CommitBatchBudgetLimits } from "./utils/commit-block-planner.commit-scheduler-evidence-key.js";
import {
  buildCommitTxCandidateSelection,
  planCommitBatchBudgets,
} from "./utils/commit-block-planner.select-commit-tx-candidates.js";
import { L2_EVENT_TRACE_BYTES } from "./utils/commit-da-material.encoding.js";
import { HISTORY_COMMIT_LANDING_MARGIN_MS } from "./utils/commit-end-time.js";

/**
 * Only the first header claims a time interval and consumes L1 events. Later
 * headers can take the remaining ordinary queue in accept order at that same
 * slot. They share the fork but start their own trace, fees and DA budget.
 */
export const continueCommit = (input: {
  readonly stream?: DaBlockStream;
  readonly first: Effect.Effect.Success<ReturnType<typeof processMpfs>>;
  readonly candidates: readonly EntryWithTimeStamp[];
  readonly cursor: MempoolDB.MempoolCursor | null;
  readonly pageLimit: number;
  readonly upTo: Date;
  readonly time: Date;
  readonly limits: CommitBatchBudgetLimits;
  readonly daFrameLimitBytes: number;
  readonly seal: CommitContinuation["seal"];
  readonly notifyParent: NotifyCommitWorkerParent | undefined;
  readonly config: Pick<
    ProcessMpfsConfig,
    | "baseLedger"
    | "nativeMpf"
    | "commitEvictions"
    | "forcedValidation"
    | "onMempoolLedgerReverted"
    | "onCommitBuildAlarm"
    | "maxTransitionSteps"
    | "maxLedgerOps"
  >;
}) =>
  Effect.gen(function* () {
    const children: CommitContinuation[] = [];
    const changes = new Map<string, Buffer | null>();
    const { time, limits, config, stream } = input;
    const streamed = stream !== undefined;
    let parent = input.first;
    let { candidates, cursor } = input;
    // A rejection can evict a descendant in the unread tail. In that case
    // let the next submission start with a fresh page.
    while (
      children.length + 1 < MAX_COMMIT_BLOCKS &&
      parent.rejectedMempoolTxHashes.length === 0 &&
      time.getTime() - Date.now() > HISTORY_COMMIT_LANDING_MARGIN_MS
    ) {
      // Validation can defer a member or reorder dependencies. Only a
      // contiguous accepted prefix leaves the page cursor valid.
      if (!parent.processedMempoolTxs.every((tx, i) => tx === candidates[i]))
        break;
      candidates = candidates.slice(parent.processedMempoolTxs.length);
      if (candidates.length < input.pageLimit && cursor !== null) {
        const page = yield* MempoolDB.retrievePage({
          after: cursor,
          limit: input.pageLimit - candidates.length,
          upTo: input.upTo,
        });
        candidates =
          candidates.length === 0
            ? page.entries
            : candidates.concat(page.entries);
        cursor = page.nextCursor;
      }
      if (candidates.length === 0) break;
      const {
        candidateSelection: { candidateTxs },
      } = planCommitBatchBudgets({
        streamed,
        candidateSelection: buildCommitTxCandidateSelection(
          candidates,
          "mempool",
        ),
        limits,
      });
      if (candidateTxs.length === 0) break;
      const additivePlan = selectAdditiveCommitFrame({
        initialWindow: {
          mode: "normal",
          endTimeMs: time.getTime(),
          includedInstantCount: 0,
          counts: { deposits: 0, forcedTransactions: 0, withdrawals: 0 },
        },
        ...commitDaSourceContributions({
          deposits: [],
          forced: [],
          withdrawals: [],
          candidates: candidateTxs,
        }),
        streamedTraceBytes: streamed ? L2_EVENT_TRACE_BYTES : undefined,
        maxInnerBytes: limits.maxDaPayloadBytes,
      });
      if (
        additivePlan.kind === "frame_hold" ||
        additivePlan.rescue !== undefined
      )
        break;
      const selected = candidateTxs.slice(0, additivePlan.candidateCount);
      for (const spent of parent.ledgerDelta.spent)
        changes.set(spent.toString("hex"), null);
      for (const { outref, output } of parent.ledgerDelta.produced)
        changes.set(outref.toString("hex"), output);
      const { client, handle, ownerBinarySha256 } = config.nativeMpf;
      stream?.nextBlock();
      const processed = yield* processMpfs(selected, {
        ...config,
        stream,
        normalDaBudget: additivePlan.normalBudget,
        fixedBlockTime: time,
        fixedBlockEndTime: time,
        txDeltas: yield* readCommitTxDeltas(selected),
        nativeMpf: {
          client,
          handle,
          ownerBinarySha256,
          parent: { root: parent.utxoRoot, changes },
        },
      });
      const included = processed.processedMempoolTxs.length;
      if (included === 0) break;
      const measuredDa = yield* verifyAdditiveCommitDaFrame({
        processed,
        additivePlan,
        daFrameInnerLimit: limits.maxDaPayloadBytes,
        daFrameLimitBytes: input.daFrameLimitBytes,
        notifyParent: input.notifyParent,
      });
      children.push({
        ...processed,
        selectedBaseUtxosRoot: parent.utxoRoot,
        seal: input.seal,
        measuredDa,
      });
      parent = processed;
    }
    return children;
  });
