import { describe, expect, it } from "vitest";

import { daAvailabilityCommitmentHash } from "../src/availability-challenge.assert-canonical-da-availability-commitment.js";
import { daAvailabilityPublishedTerminalCommitment } from "../src/availability-challenge.assert-canonical-da-availability-publication-datum.js";
import { buildDaAvailabilityCommitment } from "../src/availability-challenge.build-da-availability-commitment.js";
import {
  type DaPayloadAvailabilityAuthority,
  daPayloadAvailabilityBinding,
} from "../src/da-availability-payload-binding.js";
import type { DaAvailabilityChallengeStatus } from "../src/da-availability-state.js";
import { availabilityResponseGeometry } from "../src/index.js";

const authority: DaPayloadAvailabilityAuthority = {
  deploymentIdentity: "c7".repeat(28),
  responseGeometry: availabilityResponseGeometry({
    chunkByteLength: 4096,
    trancheByteLength: 64 * 1024,
    maxTrancheCount: 1024,
  }),
};
const headerHash = "4e".repeat(28);
const payload = Uint8Array.from(
  { length: 9_000 },
  (_, i) => (i * 31 + 7) % 256,
);
const other = Uint8Array.from(payload, (byte, i) =>
  i === 8_999 ? byte ^ 1 : byte,
);
const commitment = buildDaAvailabilityCommitment({
  ...authority,
  headerHash,
  payload,
});
const hash = daAvailabilityCommitmentHash(commitment);
const terminal = daAvailabilityPublishedTerminalCommitment(commitment);

const binding = (
  daCommitment: string,
  availabilityChallenge: DaAvailabilityChallengeStatus | null = null,
  bytes: Uint8Array = payload,
  under: DaPayloadAvailabilityAuthority = authority,
) =>
  daPayloadAvailabilityBinding({
    daCommitment,
    availabilityChallenge,
    authority: under,
    headerHash,
    payload: bytes,
  });

describe("a fetched payload against its node's availability commitment", () => {
  it("is bound to an unchallenged or Challenged node's da_commitment hash", () => {
    const challenged: DaAvailabilityChallengeStatus = {
      Challenged: { challenge_asset_name: `44414348${"00".repeat(28)}` },
    };
    for (const [commitmentHex, challenge] of [
      [hash, null],
      [hash.toUpperCase(), null],
      [hash, challenged],
    ] as const) {
      expect(binding(commitmentHex, challenge)).toBe("bound");
      expect(binding(commitmentHex, challenge, other)).toBe("mismatch");
    }
  });

  it("checks both da_commitment and Published terminal commitment", () => {
    expect(
      binding(hash, { Published: { terminal_commitment: terminal } }),
    ).toBe("bound");
    expect(
      binding(hash, { Published: { terminal_commitment: terminal } }, other),
    ).toBe("mismatch");
    expect(binding(hash, { Published: { terminal_commitment: hash } })).toBe(
      "mismatch",
    );
    expect(binding(terminal, null)).toBe("mismatch");
  });

  it("is a mismatch under another deployment's authority or for bytes that build no commitment", () => {
    expect(
      binding(hash, null, payload, {
        ...authority,
        deploymentIdentity: "c8".repeat(28),
      }),
    ).toBe("mismatch");
    expect(binding(hash, null, new Uint8Array())).toBe("mismatch");
  });
});
