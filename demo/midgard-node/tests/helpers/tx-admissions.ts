import { Effect } from "effect";

import { TxAdmissionsDB } from "../../src/database/index.js";

/**
 * Admits one transaction through the admission writer's batch write: a new
 * row, a counted duplicate, or a `TxAdmissionConflictError` when the tx id is
 * stored with other bytes. No backlog slot is reserved.
 */
export const admitTx = (request: TxAdmissionsDB.ReservedAdmissionRequest) =>
  TxAdmissionsDB.admitReservedBatch([request]).pipe(
    Effect.flatMap(([outcome]) =>
      outcome!._tag === "Success"
        ? Effect.succeed(outcome!.result)
        : Effect.fail(outcome!.error),
    ),
  );

/**
 * Claims one oldest-first batch the way the queue processor does: the lease,
 * then the payloads of the leased rows.
 */
export const claimTxBatch = (options: {
  readonly limit: number;
  readonly leaseOwner: string;
  readonly leaseDurationMs: number;
}) =>
  TxAdmissionsDB.claimBatchLease(options).pipe(
    Effect.flatMap((claimed) =>
      TxAdmissionsDB.loadClaimedPayloads({
        claimed,
        leaseOwner: options.leaseOwner,
      }),
    ),
  );
