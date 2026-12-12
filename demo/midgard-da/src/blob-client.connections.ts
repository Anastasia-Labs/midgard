import type { Connection, Libp2p, PeerId } from "@libp2p/interface";
import type { Multiaddr } from "@multiformats/multiaddr";

import { daRedialDelayMs, type DaTimer } from "./blob-net.kept-connection.js";

export type DaBlobClientMember = {
  readonly id: PeerId;
  readonly addresses: readonly Multiaddr[];
  readonly signerIndex: number;
};

export type DaFirstHopConnectionEvent =
  | {
      readonly status: "connected";
      readonly member: DaBlobClientMember;
      readonly connection: Connection;
    }
  | { readonly status: "disconnected"; readonly member: DaBlobClientMember };

/**
 * Keeps `count` connections to distinct members, dialling them and never
 * waiting to be dialled. Members are tried in signer-index order, each dial
 * taking the next member after the last one dialled that is neither
 * connected nor being dialled.
 *
 * When a connection drops, its place dials such a member at once, one other
 * than the member that dropped; when there is none it waits on the redial
 * schedule. A failed dial waits on the schedule too and then dials the next
 * member, so a member that cannot be reached does not hold the place. A
 * connection resets the schedule.
 *
 * `stop` cancels every wait and dial and closes the connections it opened,
 * aborting any whose close fails.
 */
export const keepDaFirstHopConnections = (
  node: Pick<Libp2p, "dial" | "peerStore">,
  members: readonly DaBlobClientMember[],
  count: number,
  onChange: (event: DaFirstHopConnectionEvent) => void,
  timer: DaTimer,
): { stop(): Promise<void> } => {
  const order = [...members].sort((a, b) => a.signerIndex - b.signerIndex);
  const taken = new Set<DaBlobClientMember>();
  const open = new Set<Connection>();
  const cancels = new Set<() => void>();
  let cursor = 0;
  let stopped = false;

  const nextFree = (
    except?: DaBlobClientMember,
  ): DaBlobClientMember | undefined => {
    for (let step = 0; step < order.length; step += 1) {
      const member = order[(cursor + step) % order.length]!;
      if (!taken.has(member) && member !== except) {
        cursor = (cursor + step + 1) % order.length;
        return member;
      }
    }
    return undefined;
  };

  const place = () => {
    let failures = 0;

    const wait = () => {
      const cancel = timer(() => {
        cancels.delete(cancel);
        next();
      }, daRedialDelayMs(failures));
      cancels.add(cancel);
      failures += 1;
    };

    const next = (except?: DaBlobClientMember) => {
      if (stopped) {
        return;
      }
      const member = nextFree(except);
      if (member === undefined) {
        wait();
      } else {
        void dial(member);
      }
    };

    const dial = async (member: DaBlobClientMember) => {
      taken.add(member);
      const dialing = new AbortController();
      const abort = () => {
        dialing.abort();
      };
      cancels.add(abort);
      let connection: Connection | undefined;
      try {
        await node.peerStore.merge(member.id, {
          multiaddrs: [...member.addresses],
        });
        connection = await node.dial(member.id, { signal: dialing.signal });
      } catch {
        connection = undefined;
      } finally {
        cancels.delete(abort);
      }
      if (stopped) {
        if (connection !== undefined) {
          await closeOrAbort(connection);
        }
        return;
      }
      if (connection?.status !== "open") {
        taken.delete(member);
        wait();
        return;
      }
      failures = 0;
      open.add(connection);
      // libp2p's event targets register a wrapper of each listener, which
      // `removeEventListener` leaves in place; it checks `stopped` instead.
      connection.addEventListener(
        "close",
        () => {
          open.delete(connection);
          taken.delete(member);
          if (stopped) {
            return;
          }
          onChange({ status: "disconnected", member });
          next(member);
        },
        { once: true },
      );
      onChange({ status: "connected", member, connection });
    };

    next();
  };

  for (let index = 0; index < Math.min(count, order.length); index += 1) {
    place();
  }

  return {
    async stop() {
      stopped = true;
      for (const cancel of cancels) {
        cancel();
      }
      cancels.clear();
      await Promise.all([...open].map(closeOrAbort));
    },
  };
};

/**
 * A close rejects when the connection is reset while it closes, and one that
 * times out leaves the connection open; either way it is aborted.
 */
const closeOrAbort = async (connection: Connection): Promise<void> => {
  try {
    await connection.close();
  } catch (error) {
    connection.abort(new Error("DA client stopped", { cause: error }));
  }
};
