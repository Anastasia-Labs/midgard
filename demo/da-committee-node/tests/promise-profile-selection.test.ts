import { describe, expect, it, vi } from "vitest";

import { assertCommitteePromiseEnrollment } from "../src/availability/promise-profile-selection.js";
import { CommitteeService } from "../src/committee-service.committee-service.js";
import { signPreCommitCommitteePayload } from "../src/committee-service.sign-pre-commit-payload.js";
import { committeePromiseAdoptionConfig } from "../src/config.promise-admission.js";
import { daPayloadSha256 } from "../src/da/payload.verify-da-payload-against-header.js";
import { makePayloadFixture } from "./helpers.js";
import { retentionFixture } from "./helpers/committee-retirement.js";
import { promiseAdmissionFixture } from "./helpers/promise-admission.js";

describe("explicit committee promise profile selection", () => {
  it("preserves verified ordinary signing without numerical adoption", async () => {
    const f = await promiseAdmissionFixture();
    const store = f.store;
    await assertCommitteePromiseEnrollment(f.config, store);
    const service = new CommitteeService({
      config: f.config,
      store,
      l1: f.provider,
      signer: {
        publicKeyHex: f.signerValidation.signerPublicKeyHex,
        sign: f.sign,
      },
      signerValidation: f.signerValidation,
      writeEvent: () => {},
    });
    await service.initialize();
    expect(await f.signPayload(service, f.first)).toMatchObject({ ok: true });
    expect(await f.signPayload(service, f.second)).toMatchObject({ ok: true });
    expect(await service.tick()).toMatchObject({ errors: [] });
    expect(f.sign).toHaveBeenCalledTimes(2);
    const readiness = await service.readinessSnapshot();
    expect(readiness.promiseAdmissionPolicy).toBeUndefined();
    expect(readiness.reasons.some((r) => r.includes("promise_policy"))).toBe(
      false,
    );
    expect(await store.listDaSignatures()).toHaveLength(2);
    expect(await store.getRetirementFloor()).toBeUndefined();
  });

  it("retains durable enrollment through restart and refuses missing authority before signing", async () => {
    const f = await promiseAdmissionFixture();
    const retirement = await retentionFixture(f.store);
    try {
      await retirement.compact();
      await retirement.seed(1);
      await f.store.close();
      const reopened = await f.open();
      expect(await reopened.getRetirementFloor()).toBeDefined();
      const startupRejected = await assertCommitteePromiseEnrollment(
        f.config,
        reopened,
      ).then(
        () => false,
        (error: unknown) =>
          error instanceof Error &&
          error.message.includes("missing on restart"),
      );
      const observe = vi.fn();
      const fresh = await makePayloadFixture(20);
      const result = await signPreCommitCommitteePayload(
        {
          config: f.config,
          store: reopened,
          l1: f.provider,
          signer: {
            publicKeyHex: f.signerValidation.signerPublicKeyHex,
            sign: f.sign,
          },
          signerValidation: f.signerValidation,
        },
        {
          headerHash: fresh.headerHash,
          payloadBytes: fresh.payloadCbor,
          payloadSha256: daPayloadSha256(fresh.payloadCbor),
        },
        observe,
      );
      expect(startupRejected).toBe(true);
      expect(result).toMatchObject({
        ok: false,
        reasonCode: "finite_runtime_policy_unavailable",
      });
      expect(f.sign).not.toHaveBeenCalled();
      expect(observe).toHaveBeenCalledWith(
        expect.objectContaining({
          status: "incomplete_evidence",
          reason: "finite_runtime_policy_unavailable",
        }),
      );
    } finally {
      retirement.journal.close();
    }
  });

  it("preserves the final synchronous generation fence in ordinary mode", async () => {
    const f = await promiseAdmissionFixture();
    const retirement = await retentionFixture(f.store);
    try {
      await retirement.seed(1);
      const fresh = await makePayloadFixture(20);
      const original = f.store.getRetirementFloor.bind(f.store);
      vi.spyOn(f.store, "getRetirementFloor").mockImplementationOnce(
        async () => {
          await retirement.compact();
          expect(await original()).toBeDefined();
          return undefined;
        },
      );
      await expect(
        signPreCommitCommitteePayload(
          {
            config: f.config,
            store: f.store,
            l1: f.provider,
            signer: {
              publicKeyHex: f.signerValidation.signerPublicKeyHex,
              sign: f.sign,
            },
            signerValidation: f.signerValidation,
          },
          {
            headerHash: fresh.headerHash,
            payloadBytes: fresh.payloadCbor,
            payloadSha256: daPayloadSha256(fresh.payloadCbor),
          },
          vi.fn(),
        ),
      ).rejects.toThrow("generation changed");
      expect(f.sign).not.toHaveBeenCalled();
    } finally {
      retirement.journal.close();
    }
  });

  it("refuses partial selection instead of treating it as ordinary mode", () => {
    expect(committeePromiseAdoptionConfig({})).toBeUndefined();
    expect(() =>
      committeePromiseAdoptionConfig({
        DA_PROMISE_POLICY_ARTIFACT_PATH: "/selected/policy",
      }),
    ).toThrow("Explicit promise policy adoption requires");
  });
});
