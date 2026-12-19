import { AddressInfo } from "node:net";

import { describe, expect, it } from "vitest";

import { createCommitteeApiServer } from "../src/api/server.js";

const readinessSnapshot = (
  ready: boolean,
  reasons: readonly string[] = [],
) => ({
  ready,
  deployment: {
    hubOraclePolicyId: "dep",
  },
  peer: { localPeerId: "committee-peer", signerIndex: 0 },
  reasons,
});

describe("committee node API", () => {
  it("serves process health, readiness, and manifest only", async () => {
    const api = createCommitteeApiServer({
      readiness: () => readinessSnapshot(true),
      manifest: { deployment: { fingerprint: "dep" } },
    });
    await api.listen(0, "127.0.0.1");
    try {
      const port = apiPort(api.address());
      const health = await fetch(`http://127.0.0.1:${port.toString()}/healthz`);
      expect(health.status).toBe(200);
      await expect(health.json()).resolves.toEqual({ ok: true });

      const ready = await fetch(`http://127.0.0.1:${port.toString()}/readyz`);
      expect(ready.status).toBe(200);
      await expect(ready.json()).resolves.toMatchObject({
        ready: true,
        deployment: {
          hubOraclePolicyId: "dep",
        },
        peer: { localPeerId: "committee-peer", signerIndex: 0 },
        reasons: [],
      });

      const manifest = await fetch(
        `http://127.0.0.1:${port.toString()}/v1/manifest`,
      );
      expect(manifest.status).toBe(200);
      await expect(manifest.json()).resolves.toEqual({
        deployment: { fingerprint: "dep" },
      });
    } finally {
      await api.close();
    }
  });

  it("returns 503 readiness with reasons when the snapshot is not ready", async () => {
    const api = createCommitteeApiServer({
      readiness: () => readinessSnapshot(false, ["follower unavailable"]),
    });
    await api.listen(0, "127.0.0.1");
    try {
      const port = apiPort(api.address());
      const ready = await fetch(`http://127.0.0.1:${port.toString()}/readyz`);
      expect(ready.status).toBe(503);
      await expect(ready.json()).resolves.toMatchObject({
        ready: false,
        reasons: ["follower unavailable"],
      });
    } finally {
      await api.close();
    }
  });

  it("does not expose DA payload, status, or signature routes over HTTP", async () => {
    const api = createCommitteeApiServer({
      readiness: () => readinessSnapshot(true),
    });
    await api.listen(0, "127.0.0.1");
    try {
      const port = apiPort(api.address());
      for (const resource of [
        "payload",
        "payload/metadata",
        "signature",
        "signatures",
        "status",
      ]) {
        const response = await fetch(
          `http://127.0.0.1:${port.toString()}/v1/deployments/dep/headers/${"01".repeat(
            28,
          )}/${resource}`,
        );
        expect(response.status, resource).toBe(404);
      }
    } finally {
      await api.close();
    }
  });
});

const apiPort = (address: AddressInfo | string | null): number =>
  typeof address === "object" && address !== null
    ? (address as AddressInfo).port
    : 0;
