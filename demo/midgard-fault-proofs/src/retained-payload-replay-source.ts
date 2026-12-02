/**
 * One classification's view of the retained DA payloads: every read of a
 * header's payload within it sees the first verified fetch. Create it at the
 * operation boundary; failed reads are not captured, so the fetch owner's
 * retries still apply.
 *
 * Supports both:
 * - a modular `@al-ft/midgard-da` `DaReader` (keyless `CommitteeDaBackend`,
 *   native `CelestiaDaBackend`, or `InMemoryDaBackend`) via `createDaReadSnapshot`,
 * - legacy `RetainedDaPayloadSource[]` verified against the block's immutable
 *   on-chain `da_commitment` + optional `availability_challenge`
 *   (`SDK.daPayloadAvailabilityBinding`).
 */
import { unwrapDaPayload } from "@al-ft/midgard-core/da-payload-envelope";
import { DA_TRANSPORT_LIMITS } from "@al-ft/midgard-core/da-transport";
import {
  createDaReadSnapshot,
  type DaChallengeStatus,
  type DaReader,
} from "@al-ft/midgard-da";
import type * as SDKCore from "@al-ft/midgard-sdk/core";
import * as SDK from "@al-ft/midgard-sdk/da";

import type {
  RetainedDaPayloadFetchResult,
  RetainedDaPayloadSource,
  RetainedDaPayloadVerifier,
} from "./transition-trace/fetch.admit-retained-da-provenance.js";
import { fetchRetainedDaPayloadByHeaderHash } from "./transition-trace/fetch.fetch-retained-da-payload-by-header-hash.js";

/** Retained for compatibility with callers passing a release map. */
export type RetainedPayloadReleases = Map<string, Set<string>>;

export type RetainedPayloadDaBinding = Readonly<{
  readonly daCommitment: string;
  readonly availabilityChallenge: SDKCore.DaAvailabilityChallengeStatus | null;
}>;

export type RetainedPayloadAvailability = Readonly<{
  /** The committed `da_commitment` and `availability_challenge` of the block's state-queue node. */
  binding: (headerHash: string) => Promise<RetainedPayloadDaBinding>;
  /** The deployment's commitment authority (required for `committee-v1` source verification). */
  authority?: () => SDK.DaPayloadAvailabilityAuthority;
  /** Retained for caller shape compatibility (unused under pre-commit DA). */
  releases?: RetainedPayloadReleases;
}>;

const refuse = (reason: string) => ({ ok: false as const, reason });

const toDaChallengeStatus = (
  status: SDKCore.DaAvailabilityChallengeStatus | null,
): DaChallengeStatus | null => {
  if (status === null) return null;
  if ("Challenged" in status) {
    return {
      kind: "Challenged",
      challengeAssetName: status.Challenged.challenge_asset_name,
    };
  }
  return {
    kind: "Published",
    terminalCommitment: status.Published.terminal_commitment,
  };
};

/** Verifies candidate bytes against the block's committed `da_commitment`. */
const verifierOf = async (
  availability: RetainedPayloadAvailability | undefined,
  headerHash: string,
): Promise<RetainedDaPayloadVerifier | undefined> => {
  if (availability === undefined || availability.authority === undefined) {
    return undefined;
  }
  const { daCommitment, availabilityChallenge } =
    await availability.binding(headerHash);
  const authority = availability.authority();
  return async (payload) =>
    SDK.daPayloadAvailabilityBinding({
      daCommitment,
      availabilityChallenge,
      authority,
      headerHash,
      payload,
    }) === "bound"
      ? { ok: true }
      : refuse("payload differs from the committed DA commitment");
};

export const retainedPayloadReplaySource = ({
  sources = [],
  daReader,
  retries,
  availability,
}: {
  readonly sources?: readonly RetainedDaPayloadSource[];
  readonly daReader?: DaReader | undefined;
  readonly retries?: number | undefined;
  readonly availability?: RetainedPayloadAvailability | undefined;
}): {
  readonly sources: readonly RetainedDaPayloadSource[];
  readonly payloadAt: (headerHash: string) => Promise<SDK.DaPayload>;
  /** Exact wire-format DA payload envelope bytes captured by the last `payloadAt` for `headerHash`. */
  readonly envelopeAt: (headerHash: string) => Buffer | undefined;
  /** Compatibility hook: pre-commit DA blocks are always bound on L1. */
  readonly binding: Readonly<{
    unbound: (headerHash: string) => boolean;
    release: (headerHash: string) => void;
  }>;
} => {
  const captured = new Map<
    string,
    RetainedDaPayloadFetchResult & { readonly payloadEnvelopeCbor: Buffer }
  >();
  const daSnapshot =
    daReader === undefined ? undefined : createDaReadSnapshot(daReader);

  const source: RetainedDaPayloadSource = {
    sourceId:
      daReader === undefined
        ? "retained-replay-snapshot"
        : `da-reader:${daReader.scheme}`,
    fetchPayloadByHeaderHash: async (headerHash, options) => {
      let payload = captured.get(headerHash);
      if (
        payload !== undefined &&
        options?.verifyPayload !== undefined &&
        !(await options.verifyPayload(payload.payloadEnvelopeCbor)).ok
      ) {
        payload = undefined;
      }
      if (payload === undefined) {
        if (daSnapshot !== undefined) {
          if (availability === undefined) {
            throw new Error(
              `DaReader(${daReader!.scheme}) requires availability.binding(headerHash) to supply da_commitment`,
            );
          }
          const { daCommitment, availabilityChallenge } =
            await availability.binding(headerHash);
          const verified = await daSnapshot.fetch({
            headerHash,
            daCommitment: Buffer.from(daCommitment, "hex"),
            challengeStatus: toDaChallengeStatus(availabilityChallenge),
          });
          if (options?.verifyPayload !== undefined) {
            const verdict = await options.verifyPayload(
              verified.payloadEnvelopeCbor,
            );
            if (!verdict.ok) {
              throw new Error(
                `DA reader payload failed caller verification: ${verdict.reason}`,
              );
            }
          }
          payload = {
            provenance: {
              trustClass: "public_or_permissionless_da",
              sourceId: verified.source,
              grade: "security",
            },
            sourceId: verified.source,
            sourcePeerId: verified.source,
            payloadEnvelopeCbor: Buffer.from(verified.payloadEnvelopeCbor),
            attempts: [],
          };
        } else {
          const own = await verifierOf(availability, headerHash);
          const further = options?.verifyPayload;
          const verifyPayload: RetainedDaPayloadVerifier | undefined =
            own === undefined || further === undefined
              ? (own ?? further)
              : async (bytes) => {
                  const verdict = await own(bytes);
                  return verdict.ok ? further(bytes) : verdict;
                };
          const fetched = await fetchRetainedDaPayloadByHeaderHash({
            headerHash,
            sources,
            ...(retries === undefined ? {} : { retries }),
            ...(verifyPayload === undefined ? {} : { verifyPayload }),
          });
          payload = {
            ...fetched,
            payloadEnvelopeCbor: Buffer.from(fetched.payloadEnvelopeCbor),
          };
        }
        captured.set(headerHash, payload);
      }
      return {
        ...payload,
        ok: true,
        payloadEnvelopeCbor: Buffer.from(payload.payloadEnvelopeCbor),
      };
    },
  };
  return {
    sources: [source],
    payloadAt: async (headerHash) => {
      const fetched = await source.fetchPayloadByHeaderHash(headerHash);
      if (!fetched.ok)
        throw new Error("verified retained snapshot refused its own payload");
      const maxPayloadBytes =
        daReader?.maxEnvelopeBytes ?? DA_TRANSPORT_LIMITS.maxPayloadBytes;
      const payload = await unwrapDaPayload(fetched.payloadEnvelopeCbor, {
        maxPayloadBytes,
      });
      return SDK.decodeDaPayload(Buffer.from(payload.innerBytes));
    },
    envelopeAt: (headerHash) => captured.get(headerHash)?.payloadEnvelopeCbor,
    binding: {
      unbound: () => false,
      release: (headerHash) => {
        captured.delete(headerHash);
      },
    },
  };
};
