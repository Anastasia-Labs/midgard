/** Shared harness for the CEK context-observer inline-cap test slices. */
import {
  decodeMidgardFieldPreimage,
  MIDGARD_CHUNK_BYTES_K,
} from "@al-ft/midgard-core/codec/native-tx-field-access";
import { Data } from "@lucid-evolution/lucid";
import { beforeAll, describe, expect, it } from "vitest";

import { VAN_ROSSEM_MAX_SIGNED_TX_BYTES } from "../../src/proof-fit/van-rossem.js";
import { VALIDATION_TRACE_CEK_OBSERVER_INLINE_MAX_PREIMAGE_BYTES } from "../../src/validation-trace-dispute/one-step-plan-carried.js";
import {
  expectReclaimedByKey,
  landed,
  ownReadsOf,
  spenderOf,
} from "./validation-trace-dispute-observe-copies.js";
import {
  contextObserverDrive,
  observedTrace,
  observerItemOpening,
  observerItemStepFrom,
} from "./validation-trace-dispute-one-step-context-observer-drive.js";
import { playThreads } from "./validation-trace-dispute-one-step-play.js";

const SIZE_RESERVE = 512;
const RAW_PUBLICATION_MAX_BYTES = 15_000;
const ITEM_BYTES = 30;
const fieldBytes = (observers: number) =>
  observers * ITEM_BYTES + (observers < 24 ? 1 : observers < 256 ? 2 : 3);

let largest = 1;
while (
  fieldBytes(largest + 1) <=
  VALIDATION_TRACE_CEK_OBSERVER_INLINE_MAX_PREIMAGE_BYTES
)
  largest += 1;

const CARRIERS = [
  "PrepareSelected context",
  "ContextBound",
  "ContextStaged",
  "ObserverPending",
  "ContextVerified observerFold",
  "ContextSettle",
] as const;

const READERS = [
  "ObserverPending",
  "ContextVerified observerFold",
  "ContextSettle",
] as const;

const REFERENCE_INPUTS = 510;
const INLINE_BESIDE = 271;

const driveOf = (observers: number, referenceInputs = 0) => {
  const steps = 16 * referenceInputs;
  const trace = observedTrace(observers);
  return contextObserverDrive({
    from: observerItemStepFrom(observers) + steps,
    installs: {
      ...trace,
      operatorFrom: trace.operatorFrom + steps,
      ...(referenceInputs === 0
        ? {}
        : { failingReferenceInputs: referenceInputs }),
      ...(fieldBytes(observers) > RAW_PUBLICATION_MAX_BYTES
        ? { certifies: true }
        : {}),
    },
    opening: observerItemOpening(observers),
    minFeeA: 80,
  });
};

export type ContextObserverInlineCapSlice =
  | "inline"
  | "over-one"
  | "certified"
  | "co-shape-ref"
  | "co-shape-beside";

const describeOverCase = (label: string, observers: number) => {
  describe(`validation-trace dispute runner: a CEK context step opening a required observer, its field ${label}`, () => {
    const bytes = fieldBytes(observers);
    const drive = driveOf(observers);

    beforeAll(drive.setUp, 1_800_000);

    it(
      "routes the step to the observer authenticate with the observer the fold takes first, beside how many there are",
      drive.routes,
      300_000,
    );

    it(
      "moves the thread through the observer fold and the context step's resolution to the award, and closes it",
      drive.awards,
      1_200_000,
    );

    it(`reads the field by reference: the observer authenticate, the fold and the settle read our publication${bytes > MIDGARD_CHUNK_BYTES_K ? "s" : ""} of its ${bytes.toString()} bytes, and no move carries it`, () => {
      const { scene } = drive.dispute();
      const [opener, ...others] = READERS.map((label) =>
        ownReadsOf(scene, drive.cborOf(label)),
      );
      for (const reads of others) expect(reads).toStrictEqual(opener);
      const chunks = opener!.map(({ datumCbor }) =>
        Buffer.from(Data.from<string>(datumCbor), "hex"),
      );
      expect(chunks).toHaveLength(Math.ceil(bytes / MIDGARD_CHUNK_BYTES_K));
      expect(chunks.reduce((total, chunk) => total + chunk.length, 0)).toBe(
        bytes,
      );
      if (chunks.length === 1)
        expect(decodeMidgardFieldPreimage(chunks[0]!)).toHaveLength(observers);
      for (const label of CARRIERS) {
        expect(drive.bytesOf(label)).toBeLessThan(bytes);
        if (!(READERS as readonly string[]).includes(label))
          expect(ownReadsOf(scene, drive.cborOf(label))).toStrictEqual([]);
      }
      const publishes = landed(scene).filter(({ hash }) =>
        opener!.some(({ outRef }) => outRef.startsWith(`${hash}#`)),
      );
      expect(publishes.length).toBeGreaterThan(0);
    });

    it("spends each publication back to our key address by key once the thread has left them behind", async () => {
      const dispute = drive.dispute();
      const { scene, runner, a, b } = dispute;
      const reads = ownReadsOf(scene, drive.cborOf("ObserverPending"));
      await playThreads({
        scene,
        runner,
        sides: [a, b],
        until: async () =>
          reads.every(({ outRef }) => spenderOf(scene, outRef) !== undefined),
        limit: 40,
      });
      for (const { outRef } of reads)
        expectReclaimedByKey(scene, spenderOf(scene, outRef)!);
    }, 600_000);

    it(
      "pays each move from its thread when its fee fits under the cap, and from our wallet when it does not",
      drive.pays,
    );
  });
};

const describeCoShapeCases = (
  cases: readonly (readonly [
    label: string,
    observers: number,
    byReference: boolean,
  ])[],
) => {
  describe.each(cases)(
    `validation-trace dispute runner: a CEK context step opening a required observer beside ${REFERENCE_INPUTS.toString()} reference inputs, its field %s`,
    (_, observers, byReference) => {
      const drive = driveOf(observers, REFERENCE_INPUTS);

      beforeAll(drive.setUp, 1_800_000);

      it(
        "moves the thread through the observer fold and the context step's resolution to the award, and closes it",
        drive.awards,
        1_200_000,
      );

      it(`${byReference ? "reads the field by reference" : "carries the field inline"}, its longest move within the transaction size limit less its reserve even when our wallet pays it`, () => {
        const { scene } = drive.dispute();
        expect(ownReadsOf(scene, drive.cborOf("ObserverPending"))).toHaveLength(
          byReference ? 1 : 0,
        );
        const longest = CARRIERS.reduce((most, label) =>
          drive.bytesOf(label) > drive.bytesOf(most) ? label : most,
        );
        expect(drive.bytesOf(longest)).toBeLessThanOrEqual(
          VAN_ROSSEM_MAX_SIGNED_TX_BYTES - SIZE_RESERVE,
        );
        if (!byReference)
          expect(drive.bytesOf(longest)).toBeGreaterThan(fieldBytes(observers));
      });
    },
  );
};

export const describeContextObserverInlineCap = (
  slices: readonly ContextObserverInlineCapSlice[],
): void => {
  if (slices.includes("inline")) {
    describe("validation-trace dispute runner: a CEK context step opening a required observer, its field at the inline CEK observer limit", () => {
      const drive = driveOf(largest);

      beforeAll(drive.setUp, 1_800_000);

      it(
        "routes the step to the observer authenticate with the observer the fold takes first",
        drive.routes,
        300_000,
      );

      it(
        "moves the thread through the observer fold and the context step's resolution to the award, and closes it",
        drive.awards,
        1_200_000,
      );

      it("lands its longest move within the transaction size limit less its reserve, reading no publication", () => {
        const longest = Math.max(...CARRIERS.map(drive.bytesOf));
        expect(longest).toBeLessThanOrEqual(
          VAN_ROSSEM_MAX_SIGNED_TX_BYTES - SIZE_RESERVE,
        );
        expect(longest).toBeGreaterThan(
          VAN_ROSSEM_MAX_SIGNED_TX_BYTES - 2 * SIZE_RESERVE,
        );
        for (const label of READERS)
          expect(
            ownReadsOf(drive.dispute().scene, drive.cborOf(label)),
          ).toStrictEqual([]);
      });

      it(
        "pays each move from its thread when its fee fits under the cap, and from our wallet when it does not",
        drive.pays,
      );
    });
  }
  if (slices.includes("over-one")) {
    describeOverCase(
      "one observer over the inline CEK observer limit",
      largest + 1,
    );
  }
  if (slices.includes("certified")) {
    describeOverCase(
      "past one publication's bytes",
      Math.floor(MIDGARD_CHUNK_BYTES_K / ITEM_BYTES) + 1,
    );
  }
  if (slices.includes("co-shape-ref")) {
    describeCoShapeCases([["at the inline CEK observer limit", largest, true]]);
  }
  if (slices.includes("co-shape-beside")) {
    describeCoShapeCases([
      [
        "within the inline CEK observer limit less what they add beside the field",
        INLINE_BESIDE,
        false,
      ],
      [
        "one observer past the inline CEK observer limit less what they add beside the field",
        INLINE_BESIDE + 1,
        true,
      ],
    ]);
  }
};
