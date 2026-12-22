import assert from "node:assert/strict";
import { createServer } from "node:http";
import { Agent } from "node:https";
import { test } from "node:test";

export const SITE_HOST = "app.example.org";

/** A stand-in website on a Unix socket, and the requests it saw. */
export const createSite = () => {
  const seen = [];
  let server;
  return {
    seen,
    start: async (path) => {
      server = createServer((req, res) => {
        seen.push({ url: req.url, client: req.headers["x-midgard-client-ip"] });
        req.resume();
        req.once("end", () => res.end("site"));
      });
      await new Promise((resolve) => server.listen(path, resolve));
    },
    stop: async () => {
      if (!server?.listening) return;
      await new Promise((resolve) => {
        server.close(resolve);
        server.closeAllConnections();
      });
    },
  };
};

/** Registers the website's tests in the running nginx suite. */
export const registerPublicIngressSiteTests = ({ site, seen, send, count }) => {
  test("serves the website on its own hostname, limits its actions apart from its pages, and explains an outage", async () => {
    const via = new Agent({ maxSockets: 8 });
    const visit = (path, options = {}) =>
      send(path, { host: SITE_HOST, via, ...options });
    seen.requests.length = 0;
    // The API's paths mean nothing here, and a visitor cannot name an address.
    const page = await visit("/submit", {
      headers: { "x-midgard-client-ip": "198.51.100.1" },
    });
    assert.equal(page.body, "site");
    assert.deepEqual(site.seen, [{ url: "/submit", client: "127.0.0.1" }]);
    assert.equal(seen.requests.length, 0);

    const faucet = await Promise.all(
      Array.from({ length: 30 }, () =>
        visit("/api/faucet", { method: "POST", body: "{}" }),
      ),
    );
    const tally = count(faucet);
    assert.ok(tally[429] >= 15, JSON.stringify(tally));
    const refused = faucet.find(({ status }) => status === 429);
    assert.equal(refused.retryAfter, "2");
    assert.equal(JSON.parse(refused.body).retryAfterMs, 2_000);
    assert.equal((await visit("/explorer")).status, 200);

    for (const [path, bytes] of [
      ["/api/deposit", 600_000],
      ["/api/other", 2_000],
    ]) {
      const body = Buffer.alloc(bytes);
      assert.equal((await visit(path, { method: "POST", body })).status, 413);
    }

    await site.stop();
    const down = await visit("/");
    assert.equal(down.status, 503);
    assert.match(down.headers["content-type"], /^text\/html/u);
    assert.match(
      JSON.parse((await visit("/api/status")).body).error,
      /restarting/u,
    );
    assert.equal((await send("/healthz")).status, 200);
    via.destroy();
  });
};
