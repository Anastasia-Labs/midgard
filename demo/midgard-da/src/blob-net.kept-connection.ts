import { DA_REDIAL_DELAYS_MS } from "@al-ft/midgard-core/da-blob";
import type { Connection, Libp2p, PeerId } from "@libp2p/interface";
import type { Multiaddr } from "@multiformats/multiaddr";

/** Runs `callback` once after `delayMs` and returns a function that cancels
 * it. */
export type DaTimer = (callback: () => void, delayMs: number) => () => void;

/** The timer the process runs on. */
export const systemTimer: DaTimer = (callback, delayMs) => {
  const timeout = setTimeout(callback, delayMs);
  return () => {
    clearTimeout(timeout);
  };
};

/** Wait before the next dial after `failedAttempts` drops and failed dials
 * in a row: the redial delays in order, then the last one for ever. */
export const daRedialDelayMs = (failedAttempts: number): number =>
  DA_REDIAL_DELAYS_MS[Math.min(failedAttempts, DA_REDIAL_DELAYS_MS.length - 1)];

export type DaKeptPeer = {
  readonly id: PeerId;
  readonly addresses: readonly Multiaddr[];
};

export type DaKeptConnectionEvent =
  | { readonly status: "connected"; readonly connection: Connection }
  | { readonly status: "disconnected" };

/**
 * Dials `peer` now and again after every drop or failed dial, on the redial
 * schedule, until stopped. A connection resets the schedule. `onChange`
 * hears each connection and each drop of one.
 *
 * `stop` cancels the pending redial and a dial in flight and reports nothing
 * more. It leaves an open connection open: hanging up is the caller's
 * choice.
 */
export const keepDaConnection = (
  node: Pick<Libp2p, "dial" | "peerStore">,
  peer: DaKeptPeer,
  onChange: (event: DaKeptConnectionEvent) => void,
  timer: DaTimer = systemTimer,
): { stop(): void } => {
  let failedAttempts = 0;
  let stopped = false;
  let cancelRedial: (() => void) | undefined;
  let dialing: AbortController | undefined;

  const redial = () => {
    cancelRedial = timer(() => {
      cancelRedial = undefined;
      void dial();
    }, daRedialDelayMs(failedAttempts));
    failedAttempts += 1;
  };

  // libp2p's event targets register a wrapper of each listener, so
  // `removeEventListener` cannot take this one off; it checks `stopped`
  // instead.
  const onClose = () => {
    if (stopped) {
      return;
    }
    onChange({ status: "disconnected" });
    redial();
  };

  const dial = async () => {
    dialing = new AbortController();
    try {
      await node.peerStore.merge(peer.id, { multiaddrs: [...peer.addresses] });
      const opened = await node.dial(peer.id, { signal: dialing.signal });
      if (stopped) {
        return;
      }
      if (opened.status !== "open") {
        redial();
        return;
      }
      failedAttempts = 0;
      opened.addEventListener("close", onClose, { once: true });
      onChange({ status: "connected", connection: opened });
    } catch {
      if (!stopped) {
        redial();
      }
    } finally {
      dialing = undefined;
    }
  };

  void dial();

  return {
    stop() {
      stopped = true;
      cancelRedial?.();
      dialing?.abort();
    },
  };
};
