/**
 * What this device asked for, kept here until the network's lists have it: a
 * payment just sent, a move Cardano has not recorded, an amount set aside.
 */
import { useSyncExternalStore } from "react";

import { type Activity, activityId } from "./activity.js";
import { deviceStore } from "./storage.js";

const listeners = new Set<() => void>();
const lists = new Map<string, readonly Activity[]>();
const NONE: readonly Activity[] = [];

/** Another tab of this site changed something: what is held here is old. */
addEventListener("storage", () => {
  lists.clear();
  for (const listener of listeners) listener();
});

export const readAsked = (address: string | null): readonly Activity[] => {
  if (address === null) return NONE;
  let list = lists.get(address);
  if (list === undefined) {
    list = deviceStore.read<readonly Activity[]>(`activity:${address}`) ?? NONE;
    lists.set(address, list);
  }
  return list;
};

const change = (
  address: string,
  edit: (list: readonly Activity[]) => readonly Activity[],
): void => {
  // As stored, not as held: another tab can have written a moment ago.
  const stored = deviceStore.read<readonly Activity[]>(`activity:${address}`);
  const list = edit(stored ?? readAsked(address));
  lists.set(address, list);
  deviceStore.write(`activity:${address}`, list);
  for (const listener of listeners) listener();
};

export const forgetActivity = (address: string, id: string): void =>
  change(address, (list) => list.filter((item) => activityId(item) !== id));

/**
 * Sends something with a record of it already here, so a page closed before
 * the answer loses nothing. Only a refusal takes the record back.
 */
export const sendRecorded = async <T>(
  address: string,
  item: Activity,
  send: () => Promise<T>,
): Promise<T> => {
  const id = activityId(item);
  change(address, (list) => [
    item,
    ...list.filter((other) => activityId(other) !== id),
  ]);
  try {
    return await send();
  } catch (cause) {
    forgetActivity(address, id);
    throw cause;
  }
};

export const failActivity = (
  address: string,
  id: string,
  failed: string,
): void =>
  change(address, (list) =>
    list.map((item) => (activityId(item) === id ? { ...item, failed } : item)),
  );

export const useAsked = (address: string | null): readonly Activity[] =>
  useSyncExternalStore(
    (listener) => {
      listeners.add(listener);
      return () => listeners.delete(listener);
    },
    () => readAsked(address),
  );
