import {
  DA_FIRST_HOP_ANNOUNCE_PEERS,
  DA_FIRST_HOP_BEHIND_AFTER_MS,
} from "@al-ft/midgard-core/da-blob";

import type { DaTimer } from "./blob-net.kept-connection.js";

type PeerState = { behind: boolean; cancelClock?: () => void };

/**
 * Which of the sequencer's first-hop peers each blob is announced to, and
 * which of them are behind. Peers are named by any string; time comes from
 * the timer.
 *
 * A peer is behind once an announcement to it is older than
 * DA_FIRST_HOP_BEHIND_AFTER_MS and it has requested nothing since. The clock
 * starts at the first announcement it has not answered, and any request
 * stops it and clears the mark.
 */
export class DaFirstHop {
  readonly #timer: DaTimer;
  readonly #peers = new Map<string, PeerState>();
  #rotation = 0;

  constructor(timer: DaTimer) {
    this.#timer = timer;
  }

  /** Peers in the order they were added. */
  get peers(): string[] {
    return [...this.#peers.keys()];
  }

  /** A peer added again starts with no mark and no clock. */
  add(peer: string): void {
    this.remove(peer);
    this.#peers.set(peer, { behind: false });
  }

  remove(peer: string): void {
    this.#peers.get(peer)?.cancelClock?.();
    this.#peers.delete(peer);
  }

  has(peer: string): boolean {
    return this.#peers.has(peer);
  }

  isBehind(peer: string): boolean {
    return this.#peers.get(peer)?.behind ?? false;
  }

  /**
   * The peers a new blob is announced to: DA_FIRST_HOP_ANNOUNCE_PEERS that
   * are not behind, one step further along each call, and every peer that
   * is behind; every peer when fewer are not behind. Starts the clock of
   * each.
   */
  announce(): string[] {
    const ahead = this.peers.filter((peer) => !this.isBehind(peer));
    let chosen: string[];
    if (ahead.length < DA_FIRST_HOP_ANNOUNCE_PEERS) {
      chosen = this.peers;
    } else {
      chosen = Array.from(
        { length: DA_FIRST_HOP_ANNOUNCE_PEERS },
        (_, step) => ahead[(this.#rotation + step) % ahead.length]!,
      );
      chosen.push(...this.peers.filter((peer) => this.isBehind(peer)));
      this.#rotation = (this.#rotation + 1) % ahead.length;
    }
    for (const peer of chosen) {
      this.#startClock(peer);
    }
    return chosen;
  }

  /** The peer asked the sequencer for something. */
  requested(peer: string): void {
    const state = this.#peers.get(peer);
    if (state === undefined) {
      return;
    }
    state.cancelClock?.();
    state.cancelClock = undefined;
    state.behind = false;
  }

  /** Cancels every clock. */
  stop(): void {
    for (const peer of this.peers) {
      this.remove(peer);
    }
  }

  #startClock(peer: string): void {
    const state = this.#peers.get(peer)!;
    if (state.behind || state.cancelClock !== undefined) {
      return;
    }
    state.cancelClock = this.#timer(() => {
      state.cancelClock = undefined;
      state.behind = true;
    }, DA_FIRST_HOP_BEHIND_AFTER_MS);
  }
}
