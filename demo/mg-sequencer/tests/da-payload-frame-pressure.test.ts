import {
  daPayloadFramePressureStage,
  maxDaBlockEntryBytes,
} from "@al-ft/midgard-core/da-payload-sizing";
import { Effect } from "effect";
import { describe, expect, it } from "vitest";

import { NodeConfig } from "../src/services/config.make-config.js";
import {
  assertPreSubmitDaPayloadSize,
  DA_FRAME_REFUSAL_MESSAGE,
} from "../src/workers/commit-block-header/submission.assert-pre-submit-da-payload-size.js";
import { makeTestNodeConfig } from "./helpers/test-node-config.js";

describe("DA block pressure", () => {
  const maxFrameBytes = 256 * 1024;
  const limit = maxDaBlockEntryBytes(maxFrameBytes);
  it.each([50, 75, 90] as const)(
    "reports %i percent at the first byte reaching the threshold",
    (stage) => {
      const first = Math.ceil((limit * stage) / 100);
      expect(daPayloadFramePressureStage(first - 1, limit)).toBeLessThan(stage);
      expect(daPayloadFramePressureStage(first, limit)).toBe(stage);
    },
  );
  it("refuses exactly one byte past the safe backend limit", async () => {
    const measure = (bytes: number) =>
      Effect.runPromise(
        Effect.either(
          assertPreSubmitDaPayloadSize({
            headerHash: "11".repeat(28),
            content: {
              transactions: [
                { id: Buffer.alloc(32), bytes: Buffer.alloc(bytes - 7) },
              ],
              entries: [],
            },
            maxFrameBytes,
          }),
        ).pipe(Effect.provideService(NodeConfig, makeTestNodeConfig())),
      );
    expect(await measure(limit)).toMatchObject({ _tag: "Right", right: limit });
    expect(await measure(limit + 1)).toMatchObject({
      _tag: "Left",
      left: { message: DA_FRAME_REFUSAL_MESSAGE },
    });
  });
});
