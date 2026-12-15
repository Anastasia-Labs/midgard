import {
  DaBlobGossipTopic,
  daBlobGossipTopicId,
  DaWireError,
} from "@al-ft/midgard-core/da-blob";
import {
  type DaBlobOffer,
  type DaBlockAttestation,
  type DaBlockManifest,
  decodeDaBlobOffer,
  decodeDaBlockAttestation,
  decodeDaBlockManifest,
  encodeDaBlockAttestation,
} from "@al-ft/midgard-core/da-messages";
import {
  type GossipSub,
  type Message,
  TopicValidatorResult,
} from "@libp2p/gossipsub";

import type { DaPeerRegistry } from "../da/libp2p/DaPeerRegistry.js";

/** What the member does with the gossip it accepts. `producer` is the peer
 * id of the producer that published the message. */
export type MemberGossipOptions = {
  /** Whether the manifest window holds a manifest's header. */
  readonly inManifestWindow: (header: Uint8Array) => boolean;
  readonly onOffer: (offer: DaBlobOffer, producer: string) => void;
  readonly onManifest: (
    manifest: DaBlockManifest,
    bytes: Uint8Array,
    producer: string,
  ) => void;
  readonly onAttestation: (attestation: DaBlockAttestation) => void;
};

const decoded = <T>(
  decode: (bytes: Uint8Array) => T,
  bytes: Uint8Array,
): T | undefined => {
  try {
    return decode(bytes);
  } catch (error) {
    if (error instanceof DaWireError) {
      return undefined;
    }
    throw error;
  }
};

const verdict = (accept: boolean): TopicValidatorResult =>
  accept ? TopicValidatorResult.Accept : TopicValidatorResult.Reject;

/**
 * Subscribes to the three topics and sets a validator on each, so that
 * gossipsub neither delivers nor relays a message it refuses. The origin
 * checked is the signed `from`, not the peer that relayed the message.
 *
 * - `blob-offers`: the origin has the producer role and the offer decodes.
 * - `block-manifests`: the same, and the header is inside the window.
 * - `attestations`: the origin is the registry peer of its signer index.
 *
 * Returns a function that publishes the member's own attestation. The node
 * must be started.
 */
export const acceptMemberGossip = (
  pubsub: GossipSub,
  registry: DaPeerRegistry,
  deploymentFingerprint: string,
  options: MemberGossipOptions,
): ((attestation: DaBlockAttestation) => Promise<void>) => {
  const topic = (name: DaBlobGossipTopic) =>
    daBlobGossipTopicId(deploymentFingerprint, name);
  const offers = topic(DaBlobGossipTopic.blobOffers);
  const manifests = topic(DaBlobGossipTopic.blockManifests);
  const attestations = topic(DaBlobGossipTopic.attestations);
  const fromProducer = (message: Message) =>
    message.type === "signed" &&
    registry.getByPeerId(message.from)?.roles.includes("producer") === true;

  pubsub.topicValidators.set(offers, (_relay, message) =>
    verdict(
      fromProducer(message) &&
        decoded(decodeDaBlobOffer, message.data) !== undefined,
    ),
  );
  pubsub.topicValidators.set(manifests, (_relay, message) => {
    const manifest = fromProducer(message)
      ? decoded(decodeDaBlockManifest, message.data)
      : undefined;
    return verdict(
      manifest !== undefined && options.inManifestWindow(manifest.header),
    );
  });
  pubsub.topicValidators.set(attestations, (_relay, message) => {
    const attestation = decoded(decodeDaBlockAttestation, message.data);
    return verdict(
      message.type === "signed" &&
        attestation !== undefined &&
        registry.getBySignerIndex(attestation.signerIndex)?.peerId ===
          message.from.toString(),
    );
  });

  // Only accepted messages reach the listener; each is decoded again here
  // rather than carried over from its validator.
  pubsub.addEventListener("message", ({ detail: message }) => {
    if (message.type !== "signed") {
      return;
    }
    const origin = message.from.toString();
    if (message.topic === offers) {
      options.onOffer(decodeDaBlobOffer(message.data), origin);
    } else if (message.topic === manifests) {
      options.onManifest(
        decodeDaBlockManifest(message.data),
        message.data,
        origin,
      );
    } else if (message.topic === attestations) {
      options.onAttestation(decodeDaBlockAttestation(message.data));
    }
  });
  for (const subscribed of [offers, manifests, attestations]) {
    pubsub.subscribe(subscribed);
  }

  return async (attestation) => {
    await pubsub.publish(attestations, encodeDaBlockAttestation(attestation));
  };
};
