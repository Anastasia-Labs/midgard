import { afterEach, describe, expect, it } from "vitest";

import { AvailabilityResponderAwaitingScanError as AwaitingScan } from "../../src/availability/awaiting-scan-error.js";
import { deferredAvailabilityResponder } from "../../src/availability/deferred-responder.js";
import { daPayloadSha256 } from "../../src/da/payload.verify-da-payload-against-header.js";
import type { DaSignatureRecord } from "../../src/domain.da-payload-record.js";
import {
  CD,
  commit,
  type Harness,
  harness,
  K,
  readyTick,
} from "./l1-harness.js";

const signHeader = async (
  h: Harness,
  item: Awaited<ReturnType<Harness["header"]>>,
) => {
  await expect(
    h.service.signPreCommitPayload({
      headerHash: item.headerHash,
      payloadBytes: item.payloadCbor,
      payloadSha256: daPayloadSha256(item.payloadCbor),
    }),
  ).resolves.toMatchObject({ ok: true });
};

/** A republished signature follows its header's chain point; the rest stays. */
const withoutPoint = (rows: readonly DaSignatureRecord[]) =>
  rows.map(({ l1ChainPoint: _point, ...rest }) => rest);

export const registerL1AbsorptionTests = () => {
  describe("L1 absorption on the follower (rollbacks below k)", () => {
    const open: Harness[] = [];
    afterEach(async () => {
      for (const h of open.splice(0)) await h.close();
    });
    const start = async (): Promise<Harness> => {
      const h = await harness();
      open.push(h);
      return h;
    };

    // The commit is signed before L1 submission, then lands at depth cd; a
    // rollback of cd or more blocks takes its block off the chain.
    it.each([
      [1, false],
      [CD, true],
      [CD + 1, true],
    ] as const)(
      "absorbs a rollback of depth %i across a signed decision: it keeps ticking, is ready within one tick, and keeps the decision without re-signing it",
      async (rollback, removesCommit) => {
        const h = await start();
        const first = await h.header(3);
        await signHeader(h, first);
        h.forward();
        h.forward();
        commit(h, first);
        await h.synced();
        await expect(readyTick(h)).resolves.toMatchObject({
          scannedHeaders: 1,
          errors: [],
        });
        const decided = await h.committeeStore.listDaSignatures(
          first.headerHash,
        );
        expect(decided).toHaveLength(1);

        h.backward(rollback);
        await h.synced();
        // The first tick after the rollback decides again, and is ready.
        await expect(readyTick(h)).resolves.toMatchObject({
          errors: [],
        });
        expect(
          withoutPoint(
            await h.committeeStore.listDaSignatures(first.headerHash),
          ),
        ).toEqual(withoutPoint(decided));
        expect(
          (await h.committeeStore.listSignedDecisions()).map(
            ({ headerHash }) => headerHash,
          ),
        ).toEqual([first.headerHash]);

        // The commit lands again (the same transaction) when it was rolled
        // back, and the chain grows past cd: still the one decision.
        if (removesCommit) commit(h, first);
        else for (let i = 0; i < rollback; i += 1) h.forward();
        await h.synced();
        await expect(readyTick(h)).resolves.toMatchObject({
          scannedHeaders: 1,
          errors: [],
        });
        expect(
          withoutPoint(
            await h.committeeStore.listDaSignatures(first.headerHash),
          ),
        ).toEqual(withoutPoint(decided));
      },
    );

    it("prunes the replaced header's decision on a fork while keeping the sibling's signed decision", async () => {
      const h = await start();
      const first = await h.header(3);
      const sibling = await h.header(4);
      await signHeader(h, first);
      h.forward();
      h.forward();
      commit(h, first);
      await h.synced();
      await expect(readyTick(h)).resolves.toMatchObject({
        scannedHeaders: 1,
        errors: [],
      });

      h.backward(CD);
      await signHeader(h, sibling);
      commit(h, sibling);
      await h.synced();
      await expect(readyTick(h)).resolves.toMatchObject({
        scannedHeaders: 1,
        errors: [],
      });
      // The replaced header's commit is on no chain and the latest final
      // block is past its end time: `cannot_land`, its decision deleted.
      const endTimeMs = Number(first.header.endTime);
      const view = h.service.latestL1View();
      expect(view?.finalBlockTimeMs).toBeGreaterThan(endTimeMs);
      const decided = await h.committeeStore.listSignedDecisions();
      expect(decided).toMatchObject([{ headerHash: sibling.headerHash }]);
      const firstRows = await h.committeeStore.listDaSignatures(
        first.headerHash,
      );
      expect(firstRows).toEqual([]);
    });

    it("stays ready once every other output of the protocol-init tx is spent k deep: the hub oracle keeps it", async () => {
      const h = await start();
      const first = await h.header(3);
      await signHeader(h, first);
      h.correct();
      commit(h, first, K + 2);
      const status = await h.synced();
      expect(status.prune.prunedThroughSlot).toBeGreaterThan(0);
      expect(status.protocolInit).toBe("seen");
      await expect(readyTick(h)).resolves.toMatchObject({
        scannedHeaders: 1,
        errors: [],
      });
    });

    it("holds, unready with rollback_beyond_k, on a rollback deeper than k, the process up and the decision kept", async () => {
      const h = await start();
      const first = await h.header(3);
      await signHeader(h, first);
      h.forward();
      h.forward();
      commit(h, first, K + 1);
      await h.synced();
      await expect(readyTick(h)).resolves.toMatchObject({
        scannedHeaders: 1,
        errors: [],
      });
      const decided = await h.committeeStore.listDaSignatures(first.headerHash);
      const tip = await h.availabilityReads.readBoundary();
      const idle = { challenges: 0, status: "idle" as const };
      const responder = deferredAvailabilityResponder(h.l1, async () => ({
        responder: { drain: async () => idle },
        close: () => undefined,
      }));

      h.backward(K + 1);
      await h.reached((current) => current.state === "intervention");
      for (let i = 0; i < 2; i += 1) {
        const result = await h.service.tick();
        expect(result.scannedHeaders).toBe(0);
        expect(result.held).toEqual([
          expect.stringMatching(/^rollback_beyond_k: /u),
        ]);
        const snapshot = await h.service.readinessSnapshot();
        expect(snapshot.ready).toBe(false);
        expect(snapshot.reasons).toEqual([
          expect.stringMatching(/^rollback_beyond_k: /u),
        ]);
        expect(snapshot.l1Source).toMatchObject({
          status: "intervention",
          intervention: expect.stringMatching(/^rollback_beyond_k: /u),
        });
        // Availability, promise and retirement reads hold on it too.
        const refused = h.availabilityReads.readBoundary();
        await expect(refused).rejects.toBeInstanceOf(AwaitingScan);
        await expect(refused).rejects.toThrow(/rollback_beyond_k: /u);
        await expect(responder.responder.drain()).resolves.toMatchObject({
          status: "awaiting_scan",
          detail: expect.stringMatching(/rollback_beyond_k: /u),
        });
      }
      // The store kept its view: only the readiness gate holds the reads.
      await expect(h.availabilityReads.viewValid(tip.view)).resolves.toBe(true);
      // The loop stopped on the intervention without failing; the
      // committee keeps ticking and serving its readiness.
      expect(h.loopOutcome()).not.toBe("rejected");
      expect(h.status()).toMatchObject({ state: "intervention" });
      expect(await h.committeeStore.listDaSignatures(first.headerHash)).toEqual(
        decided,
      );
    });
  });
};
