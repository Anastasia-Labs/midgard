/** What the running server answers besides a faucet payment. */
import { request as httpRequest } from "node:http";

import { describe, expect, it } from "vitest";

import { startServer } from "./support/app-server.js";

describe("the server", () => {
  it("serves every page route with the settings embedded as inert text", async () => {
    const { request } = await startServer({
      network: "</script><script>alert(1)",
    });
    const page = await request("/faucet");
    expect(page.status).toBe(200);
    expect(page.text).toContain("https://wallet.example.org");
    expect(page.text).not.toContain("</script><script>");
    expect(page.headers.get("content-security-policy")).toContain(
      "connect-src 'self' https://node.example.org;",
    );
    const asset = await request("/assets/app-1a2b.js");
    expect(asset.headers.get("cache-control")).toContain("immutable");
    expect((await request("/assets/gone.js")).status).toBe(404);
  });

  it("refuses oversized, mistyped and malformed requests", async () => {
    const { request } = await startServer();
    const refusal = async (
      body: string,
      headers?: Readonly<Record<string, string>>,
    ) => (await request("/api/faucet", { body, headers })).status;
    expect(await refusal(JSON.stringify({ address: "a".repeat(2_000) }))).toBe(
      413,
    );
    expect(await refusal("{}", { "Content-Type": "text/plain" })).toBe(415);
    expect(await refusal("{")).toBe(400);
    expect(await refusal(JSON.stringify({ address: "addr1mainnet" }))).toBe(
      400,
    );
    expect((await request("/api/faucet")).status).toBe(405);
  });

  it("routes a path as it was sent, as the ingress limits it", async () => {
    const { port } = await startServer();
    const post = (path: string) =>
      new Promise<number | undefined>((resolve, reject) => {
        httpRequest(
          {
            port,
            path,
            method: "POST",
            headers: { "Content-Type": "application/json" },
          },
          (response) => {
            response.resume();
            resolve(response.statusCode);
          },
        )
          .once("error", reject)
          .end("{");
      });
    expect(await post("/api/faucet?x=1")).toBe(400);
    for (const path of ["/api\\faucet", "//x/api/faucet", "/x/../api/faucet"])
      expect(await post(path)).not.toBe(400);
  });
});
