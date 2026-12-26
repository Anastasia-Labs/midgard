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
        seen.push(req.url);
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
  test("serves the website on its own hostname, limits each visitor, and explains an outage", async () => {
    const via = new Agent({ maxSockets: 8 });
    const visit = (path, options = {}) =>
      send(path, { host: SITE_HOST, via, ...options });
    seen.requests.length = 0;
    // The API's paths mean nothing here.
    const page = await visit("/submit");
    assert.equal(page.body, "site");
    assert.deepEqual(site.seen, ["/submit"]);
    assert.equal(seen.requests.length, 0);

    const body = Buffer.alloc(2_000);
    assert.equal((await visit("/api", { method: "POST", body })).status, 413);

    await site.stop();
    const down = await visit("/");
    assert.equal(down.status, 503);
    assert.match(down.headers["content-type"], /^text\/html/u);
    assert.match(
      JSON.parse((await visit("/api/status")).body).error,
      /restarting/u,
    );
    assert.equal((await send("/healthz")).status, 200);

    // Last: it uses up this address's allowance.
    const burst = await Promise.all(
      Array.from({ length: 250 }, () => visit("/api/status")),
    );
    const tally = count(burst);
    assert.ok(tally[503] >= 100 && tally[429] > 0, JSON.stringify(tally));
    const refused = burst.find(({ status }) => status === 429);
    assert.equal(refused.retryAfter, "2");
    assert.equal(JSON.parse(refused.body).retryAfterMs, 2_000);
    via.destroy();
  });
};
