import { performance } from "node:perf_hooks";

import { Pool } from "undici";

/**
 * The synthetic client addresses of a spread: one per IPv4 /24, taken from
 * the benchmarking range 198.18.0.0/15 (RFC 2544), so no two share the
 * node's per-client or per-prefix bucket and none is a real client's.
 */
export const BENCHMARK_CLIENT_ADDRESS_MAX = 512;

const assertClientSpreadCount = (count) => {
  if (
    !Number.isSafeInteger(count) ||
    count < 1 ||
    count > BENCHMARK_CLIENT_ADDRESS_MAX
  )
    throw new Error(
      `a client address spread must be 1 to ${BENCHMARK_CLIENT_ADDRESS_MAX.toString()} addresses`,
    );
};

export const benchmarkClientAddresses = (count) => {
  assertClientSpreadCount(count);
  return Array.from(
    { length: count },
    (_, index) =>
      `198.${(18 + (index >> 8)).toString()}.${(index & 255).toString()}.1`,
  );
};

/**
 * Real IPv4 loopback source addresses for local TCP spreads (one per /24 in
 * `127.1.0.0/16` and `127.2.0.0/16`, up to 512 addresses). Avoids `127.0.0.1`
 * and `127.0.0.2` so every synthetic client gets its own peer and /24 prefix
 * rate-limit bucket through `mg-node` without touching proxy loopback IPs.
 */
export const benchmarkLoopbackClientAddresses = (count) => {
  assertClientSpreadCount(count);
  return Array.from(
    { length: count },
    (_, index) =>
      `127.${(1 + (index >> 8)).toString()}.${(index & 255).toString()}.1`,
  );
};

/**
 * Round-robin FIFO semaphore over a set of client addresses. Each request
 * takes the next address with fewer than `activeMax` requests in flight so
 * every address carries an even share of the rate and never exceeds the
 * node's per-client concurrency cap.
 */
const createClientSpread = ({ addresses, activeMax }) => {
  const count = addresses.length;
  const active = new Uint32Array(count);
  const waiting = [];
  let next = 0;
  const take = () => {
    for (let step = 0; step < count; step += 1) {
      const index = (next + step) % count;
      if (active[index] < activeMax) {
        next = (index + 1) % count;
        active[index] += 1;
        let released = false;
        return {
          address: addresses[index],
          release: () => {
            if (released) return;
            released = true;
            active[index] -= 1;
            waiting.shift()?.(take());
          },
        };
      }
    }
    return undefined;
  };
  return {
    capacity: count * activeMax,
    acquire: () => {
      const client = take();
      return client === undefined
        ? new Promise((resolve) => waiting.push(resolve))
        : Promise.resolve(client);
    },
  };
};

/**
 * The stress engine's HTTP client: one undici pool per origin (or per
 * `(origin, localAddress)` when spreading real TCP connections across
 * loopback source IPs).
 *
 * Two mutually exclusive spread modes keep the sequencer's rate limiter on:
 * - `socketPath` + `socketOrigin`: Unix socket straight to `mg-sequencer`,
 *   passing each synthetic client in `x-midgard-client-ip` (198.18.x.1).
 * - `localAddressOrigin`: real TCP to `mg-node` on loopback, binding each
 *   pool to a distinct `127.1.x.1` / `127.2.x.1` source IP (with IPv4
 *   resolution via `connect: { family: 4 }`) so `mg-node` observes real
 *   per-client IPs.
 *
 * Every other origin, such as the metrics endpoint, stays on a plain TCP pool.
 */
export class BenchmarkHttpClient {
  constructor({
    connections,
    pipelining,
    timeoutMs,
    socketPath = null,
    socketOrigin = null,
    localAddressOrigin = null,
    clientSpread = null,
    clientActiveMax = null,
  }) {
    this.connections = connections;
    this.pipelining = pipelining;
    this.timeoutMs = timeoutMs;
    this.pools = new Map();
    this.socketPath = socketPath;
    this.socketOrigin =
      socketOrigin === null ? null : new URL(socketOrigin).origin;
    this.localAddressOrigin =
      localAddressOrigin === null ? null : new URL(localAddressOrigin).origin;
    this.clientActiveMax = clientActiveMax;

    if (socketPath !== null && this.localAddressOrigin !== null)
      throw new Error(
        "socketPath and localAddressOrigin are mutually exclusive",
      );
    if (socketPath !== null && this.socketOrigin === null)
      throw new Error("a node socket needs the origin it stands for");
    const spreadOrigin =
      socketPath !== null ? this.socketOrigin : this.localAddressOrigin;
    if ((spreadOrigin === null) !== (clientSpread === null))
      throw new Error(
        "a client address spread requires either a node socket or a loopback localAddressOrigin, and vice versa",
      );
    this.spreadOrigin = spreadOrigin;
    if (clientSpread === null) {
      this.spread = null;
      return;
    }
    if (!Number.isSafeInteger(clientActiveMax) || clientActiveMax < 1)
      throw new Error("a client address spread needs a per-client cap");
    const addresses =
      this.localAddressOrigin !== null
        ? benchmarkLoopbackClientAddresses(clientSpread)
        : benchmarkClientAddresses(clientSpread);
    this.spread = createClientSpread({
      addresses,
      activeMax: clientActiveMax,
    });
    // At most `connections * pipelining` requests are in flight, so a spread
    // with room for that many never runs out of addresses.
    if (connections * pipelining > this.spread.capacity)
      throw new Error(
        `${(connections * pipelining).toString()} requests in flight exceed the ${this.spread.capacity.toString()} the client address spread can hold`,
      );
  }

  poolFor(url, localAddress = null) {
    const parsed = new URL(url);
    const poolKey =
      localAddress === null
        ? parsed.origin
        : `${parsed.origin}|${localAddress}`;
    let pool = this.pools.get(poolKey);
    if (pool === undefined) {
      pool = new Pool(parsed.origin, {
        connections:
          localAddress === null
            ? this.connections
            : Math.min(this.connections, this.clientActiveMax),
        pipelining: this.pipelining,
        headersTimeout: this.timeoutMs,
        bodyTimeout: this.timeoutMs,
        ...(localAddress !== null
          ? {
              localAddress,
              connect: { family: 4 },
            }
          : this.socketPath !== null && parsed.origin === this.socketOrigin
            ? { connect: { socketPath: this.socketPath } }
            : {}),
      });
      this.pools.set(poolKey, pool);
    }
    return pool;
  }

  async request(url, options = {}) {
    const parsed = new URL(url);
    const startedAt = performance.now();
    const client =
      this.spread !== null && parsed.origin === this.spreadOrigin
        ? await this.spread.acquire()
        : null;
    try {
      const localAddress =
        client !== null && this.localAddressOrigin !== null
          ? client.address
          : null;
      const pool = this.poolFor(url, localAddress);
      const response = await pool.request({
        method: options.method ?? "GET",
        path: `${parsed.pathname}${parsed.search}`,
        headers:
          client !== null && this.socketPath !== null
            ? { ...options.headers, "x-midgard-client-ip": client.address }
            : options.headers,
        body: options.body,
        headersTimeout: this.timeoutMs,
        bodyTimeout: this.timeoutMs,
      });
      const text = await response.body.text();
      const latencyMs = performance.now() - startedAt;
      return {
        status: response.statusCode,
        ok: response.statusCode >= 200 && response.statusCode < 300,
        body: text,
        latencyMs,
        json() {
          return text.length === 0 ? {} : JSON.parse(text);
        },
      };
    } finally {
      client?.release();
    }
  }

  async close() {
    await Promise.all(Array.from(this.pools.values(), (pool) => pool.close()));
  }
}
