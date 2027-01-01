/** What the running server answers. */
import { describe, expect, it } from "vitest";

import { startServer } from "./support/app-server.js";

describe("the server", () => {
  it("serves every page route with the settings embedded as inert text", async () => {
    const request = await startServer({
      network: "</script><script>alert(1)",
    });
    const page = await request("/status");
    expect(page.status).toBe(200);
    expect(page.text).toContain("https://wallet.example.org");
    expect(page.text).not.toContain("</script><script>");
    expect(page.headers.get("content-security-policy")).toContain(
      "connect-src 'self' https://node.example.org;",
    );
    const asset = await request("/assets/app-1a2b.js");
    expect(asset.headers.get("cache-control")).toContain("immutable");
  });

  it("answers what it does not serve with an error, never the page", async () => {
    const request = await startServer();
    expect((await request("/assets/gone.js")).status).toBe(404);
    expect((await request("/api/gone")).status).toBe(404);
    expect((await request("/status", "POST")).status).toBe(405);
  });
});
