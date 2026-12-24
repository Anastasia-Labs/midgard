import assert from "node:assert/strict";
import { rmSync } from "node:fs";
import { createServer } from "node:http";
import { Agent } from "node:https";
import { test } from "node:test";

/** A stand-in read node on a Unix socket, and the requests it saw. */
export const createReadNode = () => {
  const seen = [];
  let server;
  let socketPath;
  return {
    seen,
    start: async (path) => {
      socketPath = path;
      server = createServer((req, res) => {
        seen.push(`${req.method} ${req.url}`);
        req.resume();
        req.once("end", () => {
          res.writeHead(200, {
            "content-type": "application/json",
            "access-control-allow-origin": "*",
            "access-control-expose-headers": "Retry-After, X-Midgard-Soft-Head",
          });
          res.end('{"from":"read"}');
        });
      });
      await new Promise((resolve) => server.listen(path, resolve));
    },
    /** Stops it and returns the socket path it served. */
    stop: async () => {
      if (server === undefined) return undefined;
      await new Promise((resolve) => {
        server.close(resolve);
        server.closeAllConnections();
      });
      rmSync(socketPath, { force: true });
      return socketPath;
    },
  };
};

/** Registers the read-route tests in the running nginx suite. */
export const registerPublicIngressReadTests = ({
  reads,
  seen,
  send,
  count,
  headerCount,
}) => {
  test("serves L2 reads from the read node, caps their bodies and refuses a flood of them from one address", async () => {
    seen.requests.length = 0;
    reads.seen.length = 0;
    const paths = [
      "/utxos?address=a",
      "/utxo?txOutRef=00",
      "/blocks",
      "/block?header_hash=00",
      "/tx?tx_hash=00",
      "/tx-status?tx_hash=00",
      "/txs",
      "/deposits?address=a",
      "/deposit-status?event_id=00",
      "/withdrawals?address=a",
      "/withdrawal-status?event_id=00",
      "/forced-transactions?header_hash=00",
      "/bridged-policies",
      "/sync-status",
      "/protocol-info",
    ];
    for (const path of paths) {
      const reply = await send(path);
      assert.equal(reply.body, '{"from":"read"}', path);
      assert.equal(
        reply.headers["access-control-expose-headers"],
        "Retry-After, X-Midgard-Soft-Head",
      );
      assert.equal(headerCount(reply, "access-control-allow-origin"), 1);
    }
    const post = (path, bytes) =>
      send(path, {
        method: "POST",
        body: Buffer.alloc(bytes),
        via: new Agent({ keepAlive: false }),
      });
    assert.equal((await post("/utxos?by-outrefs", 131_072)).status, 200);
    assert.equal((await post("/utxos?by-outrefs", 131_073)).status, 413);
    assert.equal((await post("/tx/evaluate", 1_048_576)).status, 200);
    assert.equal((await post("/tx/evaluate", 1_048_577)).status, 413);
    assert.deepEqual(reads.seen, [
      ...paths.map((path) => `GET ${path}`),
      "POST /utxos?by-outrefs",
      "POST /tx/evaluate",
    ]);
    // The sequencer keeps every other route, a longer path included.
    assert.equal((await send("/pipeline-status")).body, '{"ok":true}');
    assert.equal((await send("/txs/other")).body, '{"ok":true}');
    assert.deepEqual(
      seen.requests.map(({ url }) => url),
      ["/pipeline-status", "/txs/other"],
    );
    for (const [path, requests] of [
      ["/utxos?address=a", 150],
      ["/tx/evaluate", 40],
    ]) {
      const flood = await Promise.all(
        Array.from({ length: requests }, () => send(path)),
      );
      const refused = flood.find(({ status }) => status === 429);
      assert.ok(refused, `${path} ${JSON.stringify(count(flood))}`);
      assert.equal(refused.retryAfter, "1");
      assert.equal(refused.headers["access-control-allow-origin"], "*");
      assert.equal(JSON.parse(refused.body).errorCode, "E_HTTP_RATE_LIMITED");
    }
    // A client out of reads still submits.
    assert.equal(
      (await send("/submit", { method: "POST", body: Buffer.alloc(200) }))
        .status,
      200,
    );
  });

  test("keeps taking submissions while the read node is down", async () => {
    const socketPath = await reads.stop();
    // Past the flood before this test.
    await new Promise((resolve) => setTimeout(resolve, 200));
    const down = await send("/blocks");
    assert.equal(down.status, 503);
    assert.equal(down.retryAfter, "5");
    assert.equal(down.headers["access-control-allow-origin"], "*");
    assert.equal(
      (await send("/submit", { method: "POST", body: Buffer.alloc(200) }))
        .status,
      200,
    );
    await reads.start(socketPath);
    assert.equal((await send("/blocks")).status, 200);
  });
};
