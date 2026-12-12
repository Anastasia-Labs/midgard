import {
  DA_FIRST_HOP_BEHIND_AFTER_MS,
  DA_RECOVERY_REPUBLISH_MS,
  DA_REDIAL_DELAYS_MS,
  daFirstHopPeerCount,
} from "@al-ft/midgard-core/da-blob";
import { describe, expect, it } from "vitest";

import {
  block,
  type DaClientRig,
  daClientRig,
  headerHashOf,
  TOPICS,
  transaction,
} from "./helpers/da-client-rig.js";
import type { DaTestMember } from "./helpers/da-test-member.js";

const SIZE = 7;
const THRESHOLD = 5;
/** Members 0 to 3: the client dials members in signer order. */
const FIRST_HOP = daFirstHopPeerCount(SIZE, THRESHOLD);
/** A committee every member of which is a first-hop peer. */
const SMALL = { size: 4, threshold: 3 } as const;

const rig = daClientRig();

/** A transaction too large to share a blob with another. */
const alone = () => transaction(600_000);

/** The members the client has announced `blobId` to. */
const toldOf = (
  net: DaClientRig,
  members: readonly DaTestMember[],
  blobId: string,
) =>
  members.filter((member) =>
    member.announcedBy(net.clientNode.peerId).includes(blobId),
  );

/** Resolves once the client has announced `blobId` to `count` of
 * `members`. */
const untilTold = (
  net: DaClientRig,
  members: readonly DaTestMember[],
  blobId: string,
  count: number,
) =>
  Promise.race(
    members.map((member) =>
      member.until(() => toldOf(net, members, blobId).length >= count),
    ),
  );

const behind = (net: DaClientRig): string[] =>
  net.client
    .health()
    .firstHopPeers.filter((peer) => peer.behind)
    .map((peer) => peer.peerId);

const idBytes = (blobId: string) => Buffer.from(blobId, "hex");

/** The rig once members 0 to 3 are ready first-hop peers. */
const readyRig = async () => {
  const net = await rig.start({ size: SIZE, threshold: THRESHOLD });
  const firstHop = net.members.slice(0, FIRST_HOP);
  await net.untilReady(firstHop.map((member) => member.peerId));
  return { net, firstHop };
};

describe("the DA client's first hop", () => {
  it("marks a peer behind 5 s after an announcement it did not answer, then announces it each blob besides two others, until it requests", async () => {
    const { net, firstHop } = await readyRig();
    // Members announce nothing to one another, so a blob reaches a member
    // only from the client.
    for (const member of net.members) {
      member.hold("announce");
    }
    for (const member of firstHop) {
      member.hold("request");
    }

    await net.client.accept([alone(), alone()]);
    const first = net.offered()[0]!;
    await untilTold(net, firstHop, first, 2);
    const [slow, prompt] = toldOf(net, firstHop, first);
    for (const member of firstHop.filter((member) => member !== slow)) {
      member.release("request");
    }
    await prompt!.untilHolds([idBytes(first)]);

    net.clock.advance(DA_FIRST_HOP_BEHIND_AFTER_MS - 1);
    expect(behind(net)).toEqual([]);
    net.clock.advance(1);
    expect(behind(net)).toEqual([slow!.peerId.toString()]);

    await net.client.accept([alone()]);
    const second = net.offered()[1]!;
    await untilTold(net, firstHop, second, 3);
    const told = toldOf(net, firstHop, second);
    await Promise.all(
      told
        .filter((member) => member !== slow)
        .map((member) => member.untilHolds([idBytes(second)])),
    );
    expect(told.map((member) => member.signerIndex)).toContain(
      slow!.signerIndex,
    );
    expect(toldOf(net, firstHop, second)).toHaveLength(3);

    slow!.release("request");
    await slow!.untilHolds([first, second].map(idBytes));
    expect(behind(net)).toEqual([]);
  });

  it("reaches threshold on a recovery round when the two peers it announced a blob to never announce it, and a recovery announcement starts no clock", async () => {
    const { net, firstHop } = await readyRig();
    await net.untilMeshed(firstHop);
    for (const member of net.members) {
      member.hold("announce");
    }
    const sealed = block([transaction(1_000)]);
    let settled = false;
    const sealing = net.client.seal(sealed).finally(() => {
      settled = true;
    });
    await net.untilPublished(TOPICS.offers, 1);
    const blobId = net.offered()[0]!;
    await untilTold(net, firstHop, blobId, 2);
    const told = toldOf(net, firstHop, blobId);
    await Promise.all(
      told.map((member) =>
        member.until(() => member.signed(headerHashOf(sealed))),
      ),
    );
    for (const member of net.members) {
      if (told.includes(member)) {
        member.off("announce");
      } else {
        member.release("announce");
      }
    }
    expect(settled).toBe(false);
    expect(net.client.health().recoveryRounds).toBe(0);

    net.clock.advance(DA_RECOVERY_REPUBLISH_MS);
    const proof = await sealing;

    await net.checkProof(proof);
    expect(net.client.health().recoveryRounds).toBe(1);
    // The two that hold the blob do not request it again.
    net.clock.advance(DA_FIRST_HOP_BEHIND_AFTER_MS);
    expect(behind(net)).toEqual([]);
  });

  it("publishes to a peer as it becomes ready: a seal made with no connection reaches threshold once the dials succeed, with no recovery round", async () => {
    let denied = true;
    const net = await rig.start({
      ...SMALL,
      clientGater: { denyDialPeer: () => denied },
    });
    const [firstDelay] = DA_REDIAL_DELAYS_MS;

    const selected = transaction(1_000);
    await net.client.accept([selected]);
    await net.client.mark();
    const later = transaction(1_000);
    for (let round = 0; round < 2; round += 1) {
      await net.client.accept([later]);
      await net.client.mark();
    }
    expect(net.offered()).toEqual([]);
    const sealing = net.client.seal(block([selected]));
    await net.untilPublished(TOPICS.manifests, 1);
    await net.clock.untilWaiting(firstDelay, SMALL.size);
    expect(net.clientNode.getConnections()).toEqual([]);
    denied = false;
    net.clock.advance(firstDelay);
    const proof = await sealing;

    await net.checkProof(proof);
    expect(net.client.health().recoveryRounds).toBe(0);
    // The sealed blob is already in the manifest. Only the later blob
    // still needs an offer, even though the batch was repeated offline.
    expect(net.offered()).toHaveLength(1);
    expect(net.clock.now).toBe(firstDelay);
  });

  it("dials a member it has no connection to at once when a first-hop connection drops", async () => {
    const { net } = await readyRig();

    await net.members[0]!.node.hangUp(net.clientNode.peerId);
    await net.untilReady([net.members[FIRST_HOP]!.peerId]);

    expect(net.firstHop().map((member) => member.signerIndex)).toEqual([
      1, 2, 3, 4,
    ]);
    expect(net.clock.pending()).toEqual([]);
  });

  it("with no member left to dial, redials on the schedule, and a connection starts the schedule again", async () => {
    const blocked = new Set<string>();
    const net = await rig.start({
      ...SMALL,
      clientGater: { denyDialPeer: (peer) => blocked.has(peer.toString()) },
    });
    const dropped = net.members[0]!;
    await net.untilReady(net.members.map((member) => member.peerId));
    blocked.add(dropped.peerId.toString());

    await dropped.node.hangUp(net.clientNode.peerId);
    const schedule = [...DA_REDIAL_DELAYS_MS, DA_REDIAL_DELAYS_MS.at(-1)!];
    for (const [step, delay] of schedule.entries()) {
      await net.clock.untilWaiting(delay);
      expect(net.clock.pending()).toEqual([delay]);
      if (step === schedule.length - 1) {
        blocked.clear();
      }
      net.clock.advance(delay);
    }
    await net.untilReady([dropped.peerId]);
    expect(net.clock.pending()).toEqual([]);

    await dropped.node.hangUp(net.clientNode.peerId);
    await net.clock.untilWaiting(DA_REDIAL_DELAYS_MS[0]);
    expect(net.clock.pending()).toEqual([DA_REDIAL_DELAYS_MS[0]]);
  });
});
