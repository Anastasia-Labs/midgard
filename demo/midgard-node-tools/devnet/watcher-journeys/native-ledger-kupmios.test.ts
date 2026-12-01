import {
  createServer,
  type IncomingMessage,
  type ServerResponse,
} from "node:http";
import { createRequire } from "node:module";
import { type Socket } from "node:net";

import { nativeLedgerAuthoritySource } from "@al-ft/midgard-l1-follower/native-reward-account";
import { Kupmios, type KupmiosOptions, Lucid } from "@lucid-evolution/lucid";
import { OGMIOS_V7_PROTOCOL_PARAMETERS } from "mg-sequencer/tests/helpers/cardano-protocol-parameters";
import { describe, expect, it } from "vitest";

import { NativeLedgerKupmios } from "./native-ledger-kupmios.js";

const protocolResponse = (change: Record<string, unknown> = {}) => ({
  jsonrpc: "2.0",
  method: "queryLedgerState/protocolParameters",
  id: null,
  result: {
    ...OGMIOS_V7_PROTOCOL_PARAMETERS,
    maxReferenceScriptsSizePerTransaction: { bytes: 204_800 },
    ...change,
  },
});

const deferred = <T>() => {
  let resolve!: (value: T) => void;
  const promise = new Promise<T>((done) => {
    resolve = done;
  });
  return { promise, resolve };
};

const httpFixture = async (
  handle: (request: IncomingMessage, response: ServerResponse) => void,
) => {
  const sockets = new Set<Socket>();
  const connected = deferred<void>();
  const drained = deferred<void>();
  const server = createServer(handle);
  server.on("connection", (socket) => {
    sockets.add(socket);
    connected.resolve();
    socket.once("close", () => {
      sockets.delete(socket);
      if (sockets.size === 0) drained.resolve();
    });
  });
  await new Promise<void>((resolve, reject) => {
    server.once("error", reject);
    server.listen(0, "127.0.0.1", resolve);
  });
  const address = server.address();
  if (address === null || typeof address === "string")
    throw new Error("missing HTTP fixture address");
  return {
    url: `http://127.0.0.1:${address.port}`,
    connected: connected.promise,
    drained: drained.promise,
    liveSockets: () => sockets.size,
    close: async () => {
      server.closeAllConnections();
      await new Promise<void>((resolve, reject) =>
        server.close((error) => (error ? reject(error) : resolve())),
      );
    },
  };
};

const send = (response: ServerResponse, body: unknown) => {
  response.writeHead(200, {
    "content-type": "application/json",
    connection: "close",
  });
  response.end(JSON.stringify(body));
};

const cjsUnknown: unknown = createRequire(import.meta.url)(
  "@lucid-evolution/lucid",
);
const cjs = cjsUnknown as typeof import("@lucid-evolution/lucid");
const implementations = [
  { name: "ESM", Kupmios, Lucid },
  { name: "CommonJS", Kupmios: cjs.Kupmios, Lucid: cjs.Lucid },
];

describe.each(implementations)(
  "$name Kupmios per-instance HTTP ownership",
  (implementation) => {
    it("uses owned HTTP without changing default protocol decoding or the other provider", async () => {
      const requests: string[] = [];
      const fixture = await httpFixture((request, response) => {
        requests.push(request.headers["x-owned"]?.toString() ?? "default");
        send(response, protocolResponse());
      });
      const calls: RequestInit[] = [];
      const fetchImpl: typeof fetch = (input, init) => {
        calls.push(init ?? {});
        return fetch(input, init);
      };
      const options = { fetchImpl, ogmiosHeader: { "x-owned": "attempt" } };
      try {
        const owned = await new implementation.Kupmios(
          fixture.url,
          fixture.url,
          options,
        ).getProtocolParameters();
        const normal = await new implementation.Kupmios(
          fixture.url,
          fixture.url,
        ).getProtocolParameters();
        expect(calls).toHaveLength(1);
        expect(calls[0]?.signal).toBeInstanceOf(AbortSignal);
        expect(requests).toEqual(["attempt", "default"]);
        expect(owned).toEqual(normal);
        expect(owned).toMatchObject({
          minFeeA: 44,
          minFeeB: 155_381,
          coinsPerUtxoByte: 4_310n,
          maxTxSize: 16_384,
        });
      } finally {
        await fixture.close();
      }
    });

    it("aborts and physically drains an in-flight protocol HTTP request", async () => {
      const entered = deferred<void>();
      let lateResponse: ServerResponse | undefined;
      const fixture = await httpFixture((_, response) => {
        lateResponse = response;
        entered.resolve();
      });
      const controller = new AbortController();
      let calls = 0;
      const fetchImpl: typeof fetch = (input, init) => {
        calls++;
        return fetch(input, {
          ...init,
          signal: AbortSignal.any([
            controller.signal,
            ...(init?.signal ? [init.signal] : []),
          ]),
        });
      };
      const options = { fetchImpl, requestTimeoutMs: 2_000 };
      const pending = new implementation.Kupmios(
        fixture.url,
        fixture.url,
        options,
      ).getProtocolParameters();
      const settled = pending.then(
        () => "success",
        () => "rejected",
      );
      try {
        await entered.promise;
        expect(calls).toBe(1);
        controller.abort(new Error("owned attempt expired"));
        expect(await settled).toBe("rejected");
        if (lateResponse === undefined)
          throw new Error("missing held response");
        send(lateResponse, protocolResponse());
        expect(await settled).toBe("rejected");
        await fixture.drained;
        expect(fixture.liveSockets()).toBe(0);
      } finally {
        controller.abort();
        await fixture.close();
        await settled;
      }
    });

    it("retains the provider request timeout's physical cancellation signal", async () => {
      const fixture = await httpFixture(() => {});
      let suppliedSignal: AbortSignal | null | undefined;
      const fetchImpl: typeof fetch = (input, init) => {
        suppliedSignal = init?.signal;
        return fetch(input, init);
      };
      const options = { fetchImpl, requestTimeoutMs: 50 };
      try {
        await expect(
          new implementation.Kupmios(
            fixture.url,
            fixture.url,
            options,
          ).getProtocolParameters(),
        ).rejects.toMatchObject({ kind: "timeout" });
        expect(suppliedSignal?.aborted).toBe(true);
        await fixture.drained;
        expect(fixture.liveSockets()).toBe(0);
      } finally {
        await fixture.close();
      }
    });

    it("keeps the actual decoder's malformed protocol response refusal", async () => {
      const fixture = await httpFixture((_, response) =>
        send(response, protocolResponse({ minFeeCoefficient: "poisoned" })),
      );
      let calls = 0;
      const fetchImpl: typeof fetch = (input, init) => {
        calls++;
        return fetch(input, init);
      };
      const options = { fetchImpl };
      try {
        await expect(
          new implementation.Kupmios(
            fixture.url,
            fixture.url,
            options,
          ).getProtocolParameters(),
        ).rejects.toThrow(/Expected number/);
        expect(calls).toBe(1);
      } finally {
        await fixture.close();
      }
    });

    it("passes transport-side body-size refusal through instead of parsing oversized bytes", async () => {
      const fixture = await httpFixture((_, response) => {
        response.writeHead(200, { "content-type": "application/json" });
        response.write("x".repeat(128));
      });
      const fetchImpl: typeof fetch = async (input, init) => {
        const response = await fetch(input, init);
        if (response.body === null) throw new Error("missing response body");
        const reader = response.body.getReader();
        const firstChunk: unknown = (await reader.read()).value;
        if (!(firstChunk instanceof Uint8Array))
          throw new Error("missing binary chunk");
        if (firstChunk.byteLength > 64) {
          await reader.cancel();
          throw new Error("owned response byte limit exceeded");
        }
        throw new Error("oversize fixture did not exceed its limit");
      };
      const options = { fetchImpl, requestTimeoutMs: 2_000 };
      try {
        await expect(
          new implementation.Kupmios(
            fixture.url,
            fixture.url,
            options,
          ).getProtocolParameters(),
        ).rejects.toMatchObject({ kind: "transport" });
        await fixture.drained;
        expect(fixture.liveSockets()).toBe(0);
      } finally {
        await fixture.close();
      }
    }, 15_000);

    it("rejects an already-revoked attempt before opening a socket", async () => {
      const fixture = await httpFixture((_, response) =>
        send(response, protocolResponse()),
      );
      const controller = new AbortController();
      controller.abort(new Error("generation retired"));
      const fetchImpl: typeof fetch = (input, init) =>
        fetch(input, { ...init, signal: controller.signal });
      const options = { fetchImpl };
      try {
        await expect(
          new implementation.Kupmios(
            fixture.url,
            fixture.url,
            options,
          ).getProtocolParameters(),
        ).rejects.toMatchObject({ kind: "transport" });
        expect(fixture.liveSockets()).toBe(0);
      } finally {
        await fixture.close();
      }
    });
  },
);

describe("NativeLedgerKupmios and Lucid public initialization", () => {
  it("forwards owned fetch to Lucid's actual protocol read", async () => {
    const fixture = await httpFixture((_, response) =>
      send(response, protocolResponse()),
    );
    let calls = 0;
    const fetchImpl: typeof fetch = (input, init) => {
      calls++;
      return fetch(input, init);
    };
    const options = { fetchImpl } satisfies KupmiosOptions;
    try {
      const provider = new NativeLedgerKupmios(
        fixture.url,
        fixture.url,
        async () => undefined,
        options,
      );
      const lucid = await Lucid(provider, "Preview");
      expect(calls).toBe(1);
      expect(lucid.config().protocolParameters?.coinsPerUtxoByte).toBe(4_310n);
      await expect(
        provider.getRewardAccount("stake_test1missing"),
      ).rejects.toThrow(/requires a local node ledger/);
    } finally {
      await fixture.close();
    }
  });

  it("fails reward-account reads closed without a local ledger", async () => {
    const provider = new NativeLedgerKupmios(
      "http://127.0.0.1:1442",
      "http://127.0.0.1:1337",
      nativeLedgerAuthoritySource(undefined),
    );
    await expect(
      provider.getRewardAccount(
        "stake_test17rrxhht4hajr32nu03ymgt6dascxfukfuz5wu3qqefvcdlq4a2z47",
      ),
    ).rejects.toThrow(/requires a local node ledger/u);
  });
});
