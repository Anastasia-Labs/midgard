import type { ServerResponse } from "node:http";

import {
  computeEventMembershipProof,
  decodeWithdrawalValidityFields,
} from "../projection/event-proofs.js";
import type { FollowedEvent } from "../projection/l1-events.js";
import type { BlockPlace } from "../projection/types.js";
import { parseEventStatusLookup } from "./params.js";
import type { ReadRouteContext } from "./routes-utxo.js";

type Followed = Pick<FollowedEvent, "retiredReason"> | undefined;
type InBlock = Pick<BlockPlace, "headLevel"> | undefined;

/**
 * L1 holds an event until its block has merged, and the follower forgets it
 * some time later: gone from the follower and merged means retired.
 */
const isForgotten = (followed: Followed, block: InBlock): boolean =>
  followed === undefined &&
  (block?.headLevel === "merged" || block?.headLevel === "final");

export const depositStatus = (followed: Followed, block: InBlock) =>
  (followed?.retiredReason ?? null) !== null || isForgotten(followed, block)
    ? "consumed"
    : block === undefined
      ? "awaiting"
      : "projected";

/** `validity` is the verdict of the block that decided the order. */
export const withdrawalStatus = (
  followed: Followed,
  block: InBlock,
  validity: string | null,
) => {
  const reason = followed?.retiredReason;
  if (reason === "settled" || reason === "refunded") return reason;
  if (isForgotten(followed, block))
    return validity === "WithdrawalIsValid" ? "settled" : "refunded";
  return block === undefined ? "awaiting" : "projected";
};

/**
 * Handles `GET /deposit-status` and `GET /withdrawal-status` on `mg-node`,
 * returning L1 follower status, projection head level, validity fields, and
 * on-demand withdrawal counted-MPF + ConfirmedState MMR proofs.
 */
export const handleEventStatusRoute = async (
  method: string,
  pathname: string,
  params: URLSearchParams,
  res: ServerResponse,
  ctx: ReadRouteContext,
): Promise<boolean> => {
  const { projection, l1Events, sendJson } = ctx;

  if (method === "GET" && pathname === "/deposit-status") {
    let lookup;
    try {
      lookup = parseEventStatusLookup(params);
    } catch {
      sendJson(res, 400, { error: "Invalid request" });
      return true;
    }
    const result = await l1Events.lookupDeposit(lookup);
    if (result.kind === "conflict") {
      sendJson(res, 409, { error: result.message });
      return true;
    }
    const dep = result.kind === "found" ? result.deposit : undefined;
    const eventIdBuf =
      dep !== undefined ? Buffer.from(dep.eventIdHex, "hex") : lookup.eventId;
    const projected =
      eventIdBuf === undefined
        ? undefined
        : projection.queryDepositProjection(eventIdBuf);
    if (dep === undefined && projected === undefined) {
      sendJson(res, 404, {
        error:
          result.kind === "not_found" ? result.message : "Deposit not found",
      });
      return true;
    }
    const eventIdHex = dep?.eventIdHex ?? eventIdBuf!.toString("hex");
    sendJson(res, 200, {
      eventId: eventIdHex,
      eventInfo:
        dep?.eventInfoHex ??
        (projected !== undefined && projected.depositInfoCborHex.length > 0
          ? projected.depositInfoCborHex
          : null),
      inclusionTime:
        dep === undefined ? null : new Date(dep.inclusionTimeMs).toISOString(),
      cardanoTxHash: dep?.cardanoTxHashHex ?? null,
      ledgerTxId: dep?.ledgerTxIdHex ?? null,
      ledgerOutput: dep?.ledgerOutputHex ?? null,
      ledgerAddress: dep?.ledgerAddress ?? null,
      projectedHeaderHash: projected?.headerHashHex ?? null,
      depositsRoot:
        projected !== undefined && projected.depositsRootHex.length === 64
          ? projected.depositsRootHex
          : null,
      status: depositStatus(dep, projected),
      ...(projected === undefined ? {} : { headLevel: projected.headLevel }),
    });
    return true;
  }

  if (method === "GET" && pathname === "/withdrawal-status") {
    let lookup;
    try {
      lookup = parseEventStatusLookup(params);
    } catch {
      sendJson(res, 400, { error: "Invalid request" });
      return true;
    }
    const l1Result = await l1Events.lookupWithdrawal(lookup);
    if (l1Result.kind === "conflict") {
      sendJson(res, 409, { error: l1Result.message });
      return true;
    }
    const wd = l1Result.kind === "found" ? l1Result.withdrawal : undefined;
    const eventIdBuf =
      wd !== undefined ? Buffer.from(wd.eventIdHex, "hex") : lookup.eventId;
    const projected =
      eventIdBuf === undefined
        ? undefined
        : projection.queryWithdrawalProjection(eventIdBuf);
    if (wd === undefined && projected === undefined) {
      sendJson(res, 404, {
        error:
          l1Result.kind === "not_found"
            ? l1Result.message
            : "Withdrawal not found",
      });
      return true;
    }
    const eventIdHex = wd?.eventIdHex ?? eventIdBuf!.toString("hex");
    const validityFields =
      projected === undefined
        ? { validity: null, validityCbor: null }
        : decodeWithdrawalValidityFields(projected.withdrawalInfoCborHex);
    const membership =
      projected === undefined
        ? null
        : await computeEventMembershipProof({
            domain: "WithdrawalsRootDomain",
            expectedRootHex: projected.withdrawalsRootHex,
            entries: projection.queryBlockWithdrawalEntries(
              Buffer.from(projected.headerHashHex, "hex"),
            ),
            eventId: eventIdBuf!,
            infoCbor: Buffer.from(projected.withdrawalInfoCborHex, "hex"),
          });
    const mmrProof =
      projected !== undefined &&
      (projected.headLevel === "merged" || projected.headLevel === "final")
        ? projection.queryMergedEventBlockProof(projected.headerHashHex)
        : null;
    sendJson(res, 200, {
      eventId: eventIdHex,
      cardanoTxHash: wd?.cardanoTxHashHex ?? null,
      inclusionTime:
        wd === undefined ? null : new Date(wd.inclusionTimeMs).toISOString(),
      retiredReason: wd?.retiredReason ?? null,
      status: withdrawalStatus(wd, projected, validityFields.validity),
      headerHash: projected?.headerHashHex ?? null,
      withdrawalsRoot:
        projected !== undefined && projected.withdrawalsRootHex.length === 64
          ? projected.withdrawalsRootHex
          : null,
      ...(projected === undefined ? {} : { headLevel: projected.headLevel }),
      withdrawalInfoCbor:
        projected !== undefined && projected.withdrawalInfoCborHex.length > 0
          ? projected.withdrawalInfoCborHex
          : null,
      validity: validityFields.validity,
      validityCbor: validityFields.validityCbor,
      membership,
      mmrProof,
    });
    return true;
  }

  return false;
};
