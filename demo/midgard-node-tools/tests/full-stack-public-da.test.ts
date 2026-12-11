import {
  DaBlobProtocol,
  encodeDaBlob,
  encodeDaEntryList,
} from "@al-ft/midgard-core/da-blob";
import type {
  RetainedDaFetchAttempt,
  RetainedDaFetchAttemptStatus,
  RetainedDaPayloadSource,
} from "@al-ft/midgard-fault-proofs/transition-trace/fetch";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import type * as SDKFraudProof from "@al-ft/midgard-sdk/fraud-proof";
import { afterEach, describe, expect, it, vi } from "vitest";

import { fetchCommittedPublicDa } from "../src/full-stack/public-da.js";
import { testBlockEnvelope } from "./full-stack-celestia.fixtures.js";

const DA_PROVENANCE: SDKFraudProof.EvidenceProvenance = {
  trustClass: "public_or_permissionless_da",
  sourceId: "watcher-da-peer-1",
  grade: "security",
};

describe("public DA of a committed block", () => {
  // The public reader can lag a signing quorum that did not include member 0.
  const PEER = "12D3KooWAbcdefghijkmnopqrstuvwxyz12345";
  const STEP_LIMIT_MS = 60_000;
  const headerHash = "ab".repeat(28);
  const authority = {
    deploymentIdentity: "c7".repeat(28),
    responseGeometry: SDKDa.availabilityResponseGeometry({
      chunkByteLength: 4096,
      trancheByteLength: 64 * 1024,
      maxTrancheCount: 1024,
    }),
  };
  const binding = (payload: Buffer) => ({
    authority,
    daCommitment: SDKDa.daAvailabilityCommitmentHash(
      SDKDa.buildDaAvailabilityCommitment({
        ...authority,
        headerHash,
        payload,
      }),
    ),
  });
  /**
   * A public DA source that gives `answers` in order and then repeats the
   * last: a list of failure statuses, or the bytes it serves. Like the
   * watcher's source, it serves bytes only when the caller's verifier admits
   * them.
   */
  const scriptedSource = (
    answers: readonly (readonly RetainedDaFetchAttemptStatus[] | Buffer)[],
  ) => {
    const calls: number[] = [];
    let lastAttempts: readonly RetainedDaFetchAttempt[] = [];
    const attempt = (
      status: RetainedDaFetchAttemptStatus,
      detail: string,
    ): RetainedDaFetchAttempt => ({
      sourceId: "public-da",
      sourcePeerId: PEER,
      protocol: DaBlobProtocol.manifestByHeader,
      status,
      detail,
    });
    const source: RetainedDaPayloadSource = {
      sourceId: "public-da",
      fetchPayloadByHeaderHash: async (_headerHash, options) => {
        calls.push(Date.now());
        const answer = answers[Math.min(calls.length, answers.length) - 1]!;
        if (Buffer.isBuffer(answer)) {
          const verdict = await options?.verifyPayload?.(answer);
          if (verdict?.ok !== false)
            return {
              ok: true,
              provenance: DA_PROVENANCE,
              sourceId: "public-da",
              sourcePeerId: PEER,
              payloadEnvelopeCbor: answer,
              attempts: [],
            };
          lastAttempts = [attempt("failed_verification", verdict.reason)];
        } else
          lastAttempts = answer.map((status) =>
            attempt(status, `${status} on call ${calls.length}`),
          );
        return { ok: false, sourceId: "public-da", attempts: lastAttempts };
      },
    };
    return { source, calls, lastAttempts: () => lastAttempts };
  };

  afterEach(() => {
    vi.useRealTimers();
  });

  it("keeps asking while the committee has not stored the payload, then returns what it serves", async () => {
    const { envelope } = await testBlockEnvelope();
    vi.useFakeTimers({ toFake: ["setTimeout", "Date"] });
    const { source, calls } = scriptedSource([
      ["not_found"],
      ["not_found"],
      envelope,
    ]);
    const served = fetchCommittedPublicDa(
      source,
      headerHash,
      STEP_LIMIT_MS,
      binding(envelope),
    ).catch((error: Error) => error.message);
    await vi.runAllTimersAsync();
    expect(await served).toMatchObject({
      ok: true,
      sourcePeerId: PEER,
      payloadEnvelopeCbor: envelope,
    });
    expect(calls).toHaveLength(3);
  });

  it("fails at once on any answer other than not stored yet", async () => {
    vi.useFakeTimers({ toFake: ["setTimeout", "Date"] });
    for (const statuses of [
      ["invalid_content"],
      ["transport_error"],
      ["timeout"],
      ["not_found", "invalid_content"],
      [],
    ] as const) {
      const { source, calls, lastAttempts } = scriptedSource([statuses]);
      const failed = fetchCommittedPublicDa(
        source,
        headerHash,
        STEP_LIMIT_MS,
        binding(Buffer.from([1])),
      ).then(
        () => undefined,
        (error: Error) => error.message,
      );
      await vi.runAllTimersAsync();
      expect(await failed).toBe(
        `Public DA retrieval failed for ${headerHash}: ${JSON.stringify(lastAttempts())}`,
      );
      expect(calls).toHaveLength(1);
    }
  });

  it("refuses well-formed blobs for another commitment even when the source skips verification", async () => {
    const { envelope: committed } = await testBlockEnvelope();
    const other = await encodeDaBlob(
      encodeDaEntryList([
        { kind: "deposit", key: Buffer.from([1]), value: Buffer.from([2]) },
      ]),
    );
    const { source } = scriptedSource([other]);
    await expect(
      fetchCommittedPublicDa(
        {
          fetchPayloadByHeaderHash: async (hash) =>
            source.fetchPayloadByHeaderHash(hash),
        },
        headerHash,
        STEP_LIMIT_MS,
        binding(committed),
      ),
    ).rejects.toThrow(/differs from the canonical L1 DA commitment/u);
  });

  it("refuses at once a served copy that does not decode", async () => {
    vi.useFakeTimers({ toFake: ["setTimeout", "Date"] });
    const { source, calls } = scriptedSource([Buffer.from("820102", "hex")]);
    const failed = fetchCommittedPublicDa(
      source,
      headerHash,
      STEP_LIMIT_MS,
      binding(Buffer.from("820102", "hex")),
    ).then(
      () => undefined,
      (error: Error) => error.message,
    );
    await vi.runAllTimersAsync();
    expect(await failed).toMatch(
      `Public DA retrieval failed for ${headerHash}: [{"sourceId":"public-da","sourcePeerId":"${PEER}","protocol":"manifest-by-header","status":"failed_verification"`,
    );
    expect(calls).toHaveLength(1);
  });

  it("gives up at the step's limit with the last answer when the payload never arrives", async () => {
    vi.useFakeTimers({ toFake: ["setTimeout", "Date"] });
    const { source, calls, lastAttempts } = scriptedSource([["not_found"]]);
    const failed = fetchCommittedPublicDa(
      source,
      headerHash,
      12_000,
      binding(Buffer.from([1])),
    ).then(
      () => undefined,
      (error: Error) => error.message,
    );
    await vi.runAllTimersAsync();
    expect(await failed).toBe(
      `Public DA retrieval failed for ${headerHash}: ${JSON.stringify(lastAttempts())}`,
    );
    expect(calls.length).toBeGreaterThan(1);
    expect(calls.at(-1)! - calls[0]!).toBeGreaterThanOrEqual(12_000);
  });
});
