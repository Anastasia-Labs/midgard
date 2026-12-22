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

const read = (address: string | null): readonly Activity[] => {
  if (address === null) return NONE;
  let list = lists.get(address);
  if (list === undefined) {
    list = deviceStore.read<readonly Activity[]>(`activity:${address}`) ?? NONE;
    lists.set(address, list);
  }
  return list;
};

const write = (address: string, list: readonly Activity[]): void => {
  lists.set(address, list);
  deviceStore.write(`activity:${address}`, list);
  for (const listener of listeners) listener();
};

export const recordActivity = (address: string, item: Activity): void =>
  write(address, [item, ...read(address)]);

export const forgetActivity = (address: string, id: string): void =>
  write(
    address,
    read(address).filter((item) => activityId(item) !== id),
  );

export const failActivity = (
  address: string,
  id: string,
  failed: string,
): void =>
  write(
    address,
    read(address).map((item) =>
      activityId(item) === id ? { ...item, failed } : item,
    ),
  );

export const useAsked = (address: string | null): readonly Activity[] =>
  useSyncExternalStore(
    (listener) => {
      listeners.add(listener);
      return () => listeners.delete(listener);
    },
    () => read(address),
  );
