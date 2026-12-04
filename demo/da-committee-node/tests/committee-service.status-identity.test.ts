import type * as SDK from "@al-ft/midgard-sdk/core";
import { describe, expect, it } from "vitest";

import { statusIdentityMismatch } from "../src/committee-service.l1-tick.js";
import type { StateQueueHeaderRecord } from "../src/domain.da-payload-record.js";

const OUT_REF = `${"34".repeat(32)}#0`;
const hash = (byte: string) => byte.repeat(32);

type NodeDaState = Readonly<{
  daCommitment: string;
  availabilityChallenge: SDK.DaAvailabilityChallengeStatus | null;
}>;

const attested = (commitment: string): NodeDaState => ({
  daCommitment: commitment,
  availabilityChallenge: null,
});
const challenged = (commitment: string, asset: string): NodeDaState => ({
  daCommitment: commitment,
  availabilityChallenge: { Challenged: { challenge_asset_name: asset } },
});
const published = (commitment: string, terminal: string): NodeDaState => ({
  daCommitment: commitment,
  availabilityChallenge: { Published: { terminal_commitment: terminal } },
});

const record = (
  da: NodeDaState,
  status = "attested",
  stateQueueOutRef = OUT_REF,
): StateQueueHeaderRecord =>
  ({
    stateQueueOutRef,
    daCommitment: da.daCommitment,
    availabilityChallenge: da.availabilityChallenge,
    status,
  }) as StateQueueHeaderRecord;

/**
 * An output's datum never changes, so a stored record and this tick's record
 * of one output must carry one DA status identity; a stored merged or
 * removed record is history and never compared.
 */
describe("the stored-versus-observed DA status identity of one output", () => {
  it.each([
    [
      "Attested, another commitment",
      attested(hash("a1")),
      attested(hash("a2")),
    ],
    [
      "Challenged, another commitment",
      challenged(hash("a1"), "c1"),
      challenged(hash("a2"), "c1"),
    ],
    [
      "Challenged, another challenge asset",
      challenged(hash("a1"), "c1"),
      challenged(hash("a1"), "c2"),
    ],
    [
      "Published, another terminal",
      published(hash("a1"), hash("b1")),
      published(hash("a1"), hash("b2")),
    ],
    [
      "Attested, then Challenged",
      attested(hash("a1")),
      challenged(hash("a1"), "c1"),
    ],
  ] as const)(
    "names the output when the identity differs: %s",
    (_name, stored, observed) => {
      expect(
        statusIdentityMismatch([record(stored)], [record(observed)]),
      ).toMatch(
        new RegExp(
          `^state-queue status at unchanged output ${OUT_REF}: stored=.+, observed=.+$`,
          "u",
        ),
      );
    },
  );

  it.each([
    ["Attested", attested(hash("a1"))],
    ["Challenged", challenged(hash("a1"), "c1")],
    ["Published", published(hash("a1"), hash("b1"))],
  ] as const)("finds nothing when both agree: %s", (_name, status) => {
    expect(
      statusIdentityMismatch([record(status)], [record(status)]),
    ).toBeUndefined();
  });

  it.each(["merged", "removed"])(
    "never compares a stored %s record",
    (status) => {
      expect(
        statusIdentityMismatch(
          [record(attested(hash("a1")), status)],
          [record(attested(hash("a2")))],
        ),
      ).toBeUndefined();
    },
  );

  it("compares only records of one output", () => {
    expect(
      statusIdentityMismatch(
        [record(attested(hash("a1")), "attested", `${"56".repeat(32)}#0`)],
        [record(attested(hash("a2")))],
      ),
    ).toBeUndefined();
  });
});
