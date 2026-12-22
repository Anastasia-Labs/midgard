/** Browser storage that never fails: private windows may refuse it. */
import { config } from "./config.js";

const scoped = (name: string) =>
  `midgard:${config.hubOraclePolicyId.slice(0, 16)}:${name}`;

const box = (storage: () => Storage) => ({
  read: <T>(name: string): T | undefined => {
    try {
      const text = storage().getItem(scoped(name));
      return text === null ? undefined : (JSON.parse(text) as T);
    } catch {
      return undefined;
    }
  },
  write: (name: string, value: unknown): void => {
    try {
      if (value === undefined) storage().removeItem(scoped(name));
      else storage().setItem(scoped(name), JSON.stringify(value));
    } catch {
      // The page still works; it only forgets when closed.
    }
  },
});

/** Kept on this device, for this deployment. */
export const deviceStore = box(() => localStorage);
/** Kept until this tab closes. */
export const tabStore = box(() => sessionStorage);
