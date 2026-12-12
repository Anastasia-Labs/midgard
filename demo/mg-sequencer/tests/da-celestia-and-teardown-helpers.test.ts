import { DA_TRANSPORT_LIMITS } from "@al-ft/midgard-core/da-transport";
import {
  type DaPublisher,
  DEFAULT_CELESTIA_MAX_ENVELOPE_BYTES,
} from "@al-ft/midgard-da";
import { Constr, Data } from "@lucid-evolution/lucid";
import { afterEach, describe, expect, it } from "vitest";

import {
  decodeFieldPreimageCertificateOwner,
  type DeploymentInspectReport,
} from "../src/commands/inspect.js";
import { buildDaBondPoolPhase } from "../src/commands/teardown.actions.js";
import {
  resolveMaxDaEnvelopeBytes,
  setSequencerDaPublisherOverride,
} from "../src/da/da-backend.js";
import type { ContractDeploymentIdentityValue } from "../src/services/midgard-contracts.load-reference-script-auth-validator.js";

afterEach(() => {
  setSequencerDaPublisherOverride(undefined);
});

describe("resolveMaxDaEnvelopeBytes", () => {
  it("uses manifest.da.maxBlobBytes for celestia-v1 deployments", () => {
    const identity = {
      manifest: {
        da: {
          scheme: "celestia-v1",
          namespaceHex: "00".repeat(29),
          authorityKeyHash: "cc".repeat(28),
          maxBlobBytes: 1_500_000,
          blobEncodingVersion: 1,
        },
      },
    } as unknown as ContractDeploymentIdentityValue;

    expect(resolveMaxDaEnvelopeBytes(identity)).toBe(1_500_000);
  });

  it("falls back to DEFAULT_CELESTIA_MAX_ENVELOPE_BYTES for derived celestia-v1 configs and 64 MiB for committee-v1", () => {
    expect(
      resolveMaxDaEnvelopeBytes(undefined, {
        MIDGARD_DA_SCHEME: "celestia-v1",
      }),
    ).toBe(DEFAULT_CELESTIA_MAX_ENVELOPE_BYTES);
    expect(
      resolveMaxDaEnvelopeBytes(undefined, {
        MIDGARD_DA_SCHEME: "committee-v1",
      }),
    ).toBe(DA_TRANSPORT_LIMITS.maxPayloadBytes);
  });

  it("honors injected publisher override maxEnvelopeBytes", () => {
    setSequencerDaPublisherOverride({
      maxEnvelopeBytes: 256_000,
    } as unknown as DaPublisher);
    expect(resolveMaxDaEnvelopeBytes()).toBe(256_000);
  });
});

describe("inspect and teardown lifecycle helpers", () => {
  it("decodes valid 28-byte owner key hashes from field-preimage certificate datums", () => {
    const owner = "ab".repeat(28);
    const validDatum = Data.to(new Constr(0, [owner, "00".repeat(32)]));
    expect(decodeFieldPreimageCertificateOwner(validDatum)).toBe(owner);
    expect(
      decodeFieldPreimageCertificateOwner(Data.to(new Constr(0, ["deadbeef"]))),
    ).toBeUndefined();
    expect(decodeFieldPreimageCertificateOwner("not-hex")).toBeUndefined();
    expect(decodeFieldPreimageCertificateOwner(undefined)).toBeUndefined();
  });

  it("classifies DA bond pool teardown phases accurately across all states", () => {
    const base = {
      daBondPool: { present: false },
    } as DeploymentInspectReport;
    expect(buildDaBondPoolPhase(base, "addr_test1treasury").status).toBe(
      "skipped",
    );

    const floorOnly = {
      daBondPool: {
        present: true,
        outRef: `${"11".repeat(32)}#0`,
        status: "Bonded",
        unlockReadyNow: false,
        totalLovelace: "5000000",
        withdrawableBackingLovelace: "0",
        permanentlyLockedFloorLovelace: "5000000",
      },
    } as DeploymentInspectReport;
    expect(buildDaBondPoolPhase(floorOnly, "addr_test1treasury").status).toBe(
      "skipped",
    );

    const bonded = {
      daBondPool: {
        ...floorOnly.daBondPool,
        totalLovelace: "55000000",
        withdrawableBackingLovelace: "50000000",
      },
    } as DeploymentInspectReport;
    const bondedPhase = buildDaBondPoolPhase(bonded, "addr_test1treasury");
    expect(bondedPhase.status).toBe("manual_quorum");
    expect(bondedPhase.nextCommand).toContain("da-bond withdraw begin");

    const locked = {
      daBondPool: {
        ...bonded.daBondPool,
        status: "Withdrawing",
        unlockAtIso: "2026-12-10T00:00:00.000Z",
        unlockReadyNow: false,
      },
    } as DeploymentInspectReport;
    const lockedPhase = buildDaBondPoolPhase(locked, "addr_test1treasury");
    expect(lockedPhase.status).toBe("waiting_timelock");
    expect(lockedPhase.nextCommand).toContain(
      "complete --max --to addr_test1treasury",
    );

    const unlocked = {
      daBondPool: {
        ...locked.daBondPool,
        unlockReadyNow: true,
      },
    } as DeploymentInspectReport;
    const unlockedPhase = buildDaBondPoolPhase(unlocked, "addr_test1treasury");
    expect(unlockedPhase.status).toBe("manual_quorum");
    expect(unlockedPhase.nextCommand).toContain(
      "complete --max --to addr_test1treasury",
    );
  });
});
