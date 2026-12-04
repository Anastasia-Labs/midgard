import * as SDK from "@al-ft/midgard-sdk/core";
import { afterEach, describe, expect, it } from "vitest";

import { L1_STATE_QUEUE_UNHEALTHY } from "../../src/committee-service.l1-tick.js";
import { daPayloadSha256 } from "../../src/da/payload.verify-da-payload-against-header.js";
import { nodeDatum, queueOutput } from ".././l1-follower/queue-sim.js";
import { CD, commit, type Harness, harness, readyTick } from "./l1-harness.js";

/**
 * The finality gate on the follower's view: a header record is finalized and
 * reconciled only once its node output is cd deep in a healthy landed queue,
 * and an unhealthy queue holds both tick decisions and pre-commit signing.
 */
export const registerL1FinalityGateTests = () => {
  describe("the finality gate on the follower", () => {
    const open: Harness[] = [];
    afterEach(async () => {
      for (const h of open.splice(0)) await h.close();
    });
    const start = async (): Promise<Harness> => {
      const h = await harness();
      open.push(h);
      return h;
    };
    const finalized = async (h: Harness, headerHash: string) =>
      (await h.committeeStore.getStateQueueHeader(headerHash))?.finalized;

    it("marks a header finalized only once its commit is cd deep: false at cd - 1, true a block later", async () => {
      const h = await start();
      const first = await h.header(3);
      h.forward();
      commit(h, first, CD - 1);
      await h.synced();
      await expect(readyTick(h)).resolves.toMatchObject({
        scannedHeaders: 1,
        reconciledHeaders: 0,
      });
      expect(await finalized(h, first.headerHash)).toBe(false);

      h.forward();
      await h.synced();
      await expect(readyTick(h)).resolves.toMatchObject({
        scannedHeaders: 1,
        reconciledHeaders: 1,
      });
      expect(await finalized(h, first.headerHash)).toBe(true);
    });

    it("holds on an unhealthy landed queue (an orphan node) and refuses pre-commit signing, the header not final at any depth", async () => {
      const h = await start();
      const first = await h.header(3);
      const orphan = await h.header(4);
      h.forward();
      // A node output the root's links never reach.
      h.forward([
        {
          inputs: [h.chain.outsideInput()],
          outputs: [
            queueOutput(
              `${SDK.STATE_QUEUE_NODE_ASSET_NAME_PREFIX}${orphan.headerHash}`,
              nodeDatum(orphan.header, "aa".repeat(32), null),
            ),
          ],
          nonce: h.chain.nonce(),
        },
      ]);
      commit(h, first, CD + 1);
      await h.synced();
      for (let i = 0; i < 2; i += 1) {
        const result = await h.service.tick();
        expect(result.reconciledHeaders).toBe(0);
        expect(result.held).toEqual([
          expect.stringMatching(
            new RegExp(`^${L1_STATE_QUEUE_UNHEALTHY}: orphan_node `, "u"),
          ),
        ]);
      }
      expect(await finalized(h, first.headerHash)).toBe(false);
      await expect(
        h.service.signPreCommitPayload({
          headerHash: first.headerHash,
          payloadBytes: first.payloadCbor,
          payloadSha256: daPayloadSha256(first.payloadCbor),
        }),
      ).resolves.toMatchObject({ ok: false, reasonCode: "node_not_ready" });
      expect(await h.committeeStore.listDaSignatures(first.headerHash)).toEqual(
        [],
      );
    });
  });
};
