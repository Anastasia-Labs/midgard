import * as SDK from "@al-ft/midgard-sdk/core";
import { StateQueueError } from "@al-ft/midgard-sdk/state-queue";
import type { LucidEvolution } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import {
  poisonedHeaderHold,
  readPoisonedOwnHeaders,
} from "../../database/poisoned-own-headers.js";
import { readMergeSuccessors } from "../../services/landed-state-queue.js";
import { canSignForPaymentKeyHash } from "../utils.wallet-view.js";
import {
  classifyOldestQueuedBlockReadiness,
  mergeMaturityWindow,
} from "./merge-readiness.js";
import type { CanonicalMergeCandidateReadiness } from "./merge-to-confirmed-state.fetch-canonical-merge-candidate-readiness.js";

export const readyMergePrefix = (
  lucid: LucidEvolution,
  head: Extract<CanonicalMergeCandidateReadiness, { status: "candidate" }>,
) =>
  Effect.gen(function* () {
    const prefix = [
      {
        block: head.firstBlockUTxO,
        header: head.blockHeader,
        validFrom: head.readiness.validFromUnixTime,
        producerSigns: head.isBlockProducer,
      },
    ];
    const next = head.firstBlockUTxO.datum.next;
    if (next === "Empty") return prefix;
    const successors = yield* readMergeSuccessors(next.Key.key);
    const poisoned = yield* readPoisonedOwnHeaders.pipe(
      Effect.mapError(
        (cause) =>
          new StateQueueError({
            message: "Failed to read orphaned events for merge",
            cause,
          }),
      ),
    );
    const signers = new Map([
      [head.blockHeader.operatorVkey, head.isBlockProducer],
    ]);
    for (const element of successors) {
      if (!element || element.problems.length > 0) break;
      const node = yield* SDK.getStateQueueNodeFromStateQueueDatum(
        element.element.datum,
      );
      const producer = node.header.operatorVkey;
      const producerSigns =
        signers.get(producer) ??
        (yield* canSignForPaymentKeyHash(lucid, producer));
      signers.set(producer, producerSigns);
      const maturity = mergeMaturityWindow(lucid, Number(node.block_time), {
        isBlockProducer: producerSigns,
      });
      const readiness = classifyOldestQueuedBlockReadiness({
        headerHash: element.headerHash,
        provenFraud: node.proven_fraud,
        currentDaChallenge: node.availability_challenge,
        eventOrphaned: poisonedHeaderHold(poisoned, element.headerHash),
        nowUnixTime: head.readiness.nowUnixTime,
        readyAfterUnixTime: maturity.readyAfterUnixTime,
      });
      if (readiness.status !== "ready") break;
      prefix.push({
        block: element.element,
        header: node.header,
        validFrom: maturity.validFromUnixTime,
        producerSigns,
      });
    }
    return prefix;
  });
