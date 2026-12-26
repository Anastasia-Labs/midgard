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

  it("serves readiness and the member's health numbers as metrics", async () => {
    let ready = true;
    const api = createCommitteeApiServer({
      readiness: () => readinessSnapshot(ready),
      health: () => ({
        ok: true,
        member: {
          unheldHeaders: { count: 2, comparisonStopped: false },
          lastAttestations: {},
          rejectedBlocks: { count: 3, lastReason: "root_mismatch" },
          signedBlocks: 0,
        },
      }),
    });
    await api.listen(0, "127.0.0.1");
    const samples = async () => {
      const response = await fetch(
        `http://127.0.0.1:${apiPort(api.address()).toString()}/metrics`,
      );
      expect(response.status).toBe(200);
      expect(response.headers.get("content-type")).toContain("version=0.0.4");
      return (await response.text())
        .split("\n")
        .filter((line) => line !== "" && !line.startsWith("#"));
    };
    try {
      const counts = [
        "da_committee_unheld_headers 2",
        "da_committee_rejected_blocks_total 3",
        // The counter starts at 0, so the first block signed is an increase.
        "da_committee_signed_blocks_total 0",
      ];
      expect(await samples()).toEqual(["da_committee_ready 1", ...counts]);
      ready = false;
      expect(await samples()).toEqual(["da_committee_ready 0", ...counts]);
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
