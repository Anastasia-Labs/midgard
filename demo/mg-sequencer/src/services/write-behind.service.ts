import { Context, Effect } from "effect";

import * as MempoolTxDeltasDB from "../database/mempoolTxDeltas.js";
import { DatabaseError } from "../database/utils/common.js";

export type WriteBehindDepths = {
  readonly queueDepth: number;
  readonly pendingDepth: number;
  readonly totalDepth: number;
};

export type WriteBehindService = {
  readonly enqueueTxDeltas: (
    deltas: readonly MempoolTxDeltasDB.TxDelta[],
  ) => Effect.Effect<void, DatabaseError>;
  readonly flushNow: Effect.Effect<void, DatabaseError>;
  readonly depths: Effect.Effect<WriteBehindDepths>;
  readonly run: Effect.Effect<void>;
};

export class WriteBehind extends Context.Tag("WriteBehind")<
  WriteBehind,
  WriteBehindService
>() {}
