import {
  DEFAULT_NODE_BEHIND_MS,
  type FollowStatus,
  NODE_BEHIND_CHECK_EVERY_MS,
  type NodeBehindOptions,
} from "./status.js";

type NodeBehind = FollowStatus["nodeBehind"];

/**
 * The node-behind judgment (`FOLLOWER_NODE_BEHIND`) of a node tip, now:
 * whether its slot time is behind wall-clock time by more than the bound
 * (the wall clock only holds), or the lag is unknown because the role is
 * still reading the slot configuration (`lagMs: null`). The loop derives it
 * each time it publishes a status, from the tip and the judgment it last
 * published (`last`): a slot time that throws is logged and skips the
 * check, so the last judged result stands. `republish` has the loop publish
 * again: a slot time that was unknown calls it when its read ends.
 */
export const nodeBehindOf =
  (
    options: NodeBehindOptions | undefined,
    log: (line: string) => void,
    republish: () => void,
  ) =>
  (tip: FollowStatus["tip"], last: NodeBehind): NodeBehind => {
    if (options === undefined || tip === null) return null;
    const boundMs = options.boundMs ?? DEFAULT_NODE_BEHIND_MS;
    let startMs: number | undefined;
    try {
      startMs = options.slotTime(tip.slot, republish);
    } catch (error) {
      log(
        `node-behind check failed: ${error instanceof Error ? error.message : String(error)}`,
      );
      // An unknown lag is not a judged result.
      return last?.lagMs === null ? null : last;
    }
    if (startMs === undefined)
      return { tipSlot: tip.slot, lagMs: null, boundMs };
    const lagMs = (options.now ?? Date.now)() - startMs;
    return lagMs > boundMs ? { tipSlot: tip.slot, lagMs, boundMs } : null;
  };

/**
 * While no event arrives (a stalled node at the cursor) the tip ages with
 * no status published: a timer has the loop publish again while the
 * judgment is set (its lag grows) or differs from the published one. The
 * returned function clears the timer.
 */
export const recheckNodeBehind = (
  options: NodeBehindOptions | undefined,
  judge: ReturnType<typeof nodeBehindOf>,
  current: () => FollowStatus,
  republish: () => void,
): (() => void) => {
  if (options === undefined) return () => undefined;
  const timer = setInterval(() => {
    const { tip, nodeBehind } = current();
    if (nodeBehind !== null || judge(tip, nodeBehind) !== null) republish();
  }, options.checkEveryMs ?? NODE_BEHIND_CHECK_EVERY_MS);
  timer.unref();
  return () => clearInterval(timer);
};

/**
 * A `NodeBehindOptions.slotTime` for a role that reads the slot
 * configuration from its node: the slot's start once `read` has answered.
 * Until then a call starts the read unless one is outstanding and answers
 * undefined, and `settled` runs when the read ends. A failed read is thrown
 * to the next call, once (the check is skipped), and the call after reads
 * again.
 */
export const slotTimeOnceRead = (
  read: () => Promise<
    Readonly<{ zeroTime: number; zeroSlot: number; slotLength: number }>
  >,
): NodeBehindOptions["slotTime"] => {
  let config: Awaited<ReturnType<typeof read>> | undefined;
  let failure: { error: unknown } | undefined;
  let reading = false;
  return (slot, settled) => {
    if (config !== undefined)
      return config.zeroTime + (slot - config.zeroSlot) * config.slotLength;
    if (failure !== undefined) {
      const { error } = failure;
      failure = undefined;
      throw error;
    }
    if (!reading) {
      reading = true;
      void read()
        .then(
          (answer) => {
            config = answer;
          },
          (error: unknown) => {
            failure = { error };
          },
        )
        .then(() => {
          reading = false;
          settled();
        });
    }
    return undefined;
  };
};
