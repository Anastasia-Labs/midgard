/** Both threads resolve an unstaged writeBits step. Success uses arm 31,
 * group 12. Failures use arm 36, group 7, with the invalid index either
 * last or mid-list on the longest input. */
import {
  midgardCekWriteBitsHopData,
  midgardCekWriteBitsLoopOfWitness,
  planMidgardCekWriteBitsHops,
} from "@al-ft/midgard-validation/cek-write-bits";
import { CML, Data } from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import {
  WRITE_BITS_FAILURE_SCRIPT,
  WRITE_BITS_SCRIPT,
  WRITE_BITS_WIDE_FAILURE_SCRIPT,
} from "./support/validation-trace-dispute-loop-scripts.js";
import { loopCase } from "./support/validation-trace-dispute-one-step-loop-case.js";

describe("validation-trace dispute runner: both threads resolve a successful 200-index writeBits step and close", () =>
  loopCase({
    hex: WRITE_BITS_SCRIPT,
    group: 12,
    hops: 3,
    stagedBytes: [],
  }));

describe("validation-trace dispute runner: a writeBits failure proved by the writeBits loop", () =>
  loopCase({
    hex: WRITE_BITS_FAILURE_SCRIPT,
    failure: "writeBits",
    hops: 3,
    stagedBytes: [],
  }));

describe("validation-trace dispute runner: a writeBits failure over the longest input the loop takes, outside it mid-list", () =>
  loopCase({
    hex: WRITE_BITS_WIDE_FAILURE_SCRIPT,
    failure: "writeBits",
    hops: 2,
    stagedBytes: [],
    more: (drive) =>
      it("lands the last hop with the indices after the one outside the input as its tail", async () => {
        const witness = await drive.stepWitness();
        if (witness.kind !== "executeBuiltinWriteBitsFailure")
          throw new Error("the step is not a writeBits failure");
        const last = planMidgardCekWriteBitsHops(
          midgardCekWriteBitsLoopOfWitness(witness),
        ).at(-1)!;
        expect(last).toMatchObject({ end: 121, next: null });
        expect(last.hop.tail.length).toBe(79n);
        // The transaction carries the hop in its canonical, definite-length
        // encoding.
        expect(drive.cborOf("VerifyArm stagedWriteBitsLoop hop 2")).toContain(
          CML.PlutusData.from_cbor_hex(
            Data.to(midgardCekWriteBitsHopData(last.hop)),
          ).to_canonical_cbor_hex(),
        );
      }),
  }));
