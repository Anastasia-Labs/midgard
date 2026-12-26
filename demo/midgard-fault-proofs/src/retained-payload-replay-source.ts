/**
 * One classification's view of the retained DA payloads: every read of a
 * header's payload within it sees the first verified fetch. Create it at the
 * operation boundary; failed reads are not captured, so the fetch owner's
 * retries still apply.
 *
 * Committee peers serve manifests and blobs through RetainedDaPayloadSource.
 * A configured DaReader performs its own retrieval and commitment checks.
 */
import { DaRequestResponseProtocol } from "@al-ft/midgard-core/da-transport";
import {
  type DaChallengeStatus,
  type DaReader,
  isDaError,
} from "@al-ft/midgard-da";
import type * as SDKCore from "@al-ft/midgard-sdk/core";
import * as SDK from "@al-ft/midgard-sdk/da";

import type {
  RetainedDaPayloadFetchOptions,
  RetainedDaPayloadFetchResult,
  RetainedDaPayloadSource,
  RetainedDaPayloadVerifier,
} from "./transition-trace/fetch.admit-retained-da-provenance.js";
import { DaBlobRetainedDaSource } from "./transition-trace/fetch.da-blob-retained-da-source.js";
import { fetchRetainedDaPayloadByHeaderHash } from "./transition-trace/fetch.retained-block.js";
import {
  isRetainedDaPayloadUnavailableError,
  RetainedDaPayloadUnavailableError,
} from "./transition-trace/fetch.retained-da-payload-unavailable.js";

export type RetainedPayloadDaBinding = Readonly<{
  readonly daCommitment: string;
  readonly availabilityChallenge: SDKCore.DaAvailabilityChallengeStatus | null;
}>;

export type RetainedPayloadAvailability = Readonly<{
  /** The committed `da_commitment` and `availability_challenge` of the block's state-queue node. */
  binding: (headerHash: string) => Promise<RetainedPayloadDaBinding>;
  /** The deployment's commitment authority (required for `committee-v1` source verification). */
  authority?: () => SDK.DaPayloadAvailabilityAuthority;
}>;

const refuse = (reason: string) => ({ ok: false as const, reason });

type Retain = Parameters<typeof SDK.decodeDaBlockView>[1];

// A classification wraps its committee peers in a snapshot. Let the
// snapshot perform the verified fetch and open its transactions in one
// decode. Only this factory can register a source, never a transport.
const committeeCaptures = new WeakMap<
  RetainedDaPayloadSource,
  (headerHash: string, retain: Retain) => Promise<RetainedDaPayloadFetchResult>
>();

export const fetchClassificationPayload = (
  request: Pick<
    Parameters<typeof fetchRetainedDaPayloadByHeaderHash>[0],
    "headerHash" | "sources" | "retries"
  >,
  retain: Retain,
) => {
  const { sources, headerHash } = request;
  const capture = sources.length === 1 && committeeCaptures.get(sources[0]!);
  return capture && retain
    ? capture(headerHash, retain)
    : fetchRetainedDaPayloadByHeaderHash(request, retain);
};

const publicReplaySources = new WeakSet<RetainedDaPayloadSource>();

/**
 * True for a concrete public libp2p source, and for a source produced by
 * `retainedPayloadReplaySource` that reads only through a modular `DaReader`
 * or through public sources.
 */
export const isPublicRetainedDaSource = (
  source: RetainedDaPayloadSource,
): boolean =>
  source instanceof DaBlobRetainedDaSource || publicReplaySources.has(source);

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
  readonly payloadAt: (headerHash: string) => Promise<SDK.DaBlockView>;
  /** Exact block bytes captured for `headerHash`, in manifest order. */
  readonly envelopeAt: (headerHash: string) => Buffer | undefined;
} => {
  const captured = new Map<string, RetainedDaPayloadFetchResult>();

  const readerSourceId =
    daReader === undefined
      ? "retained-replay-snapshot"
      : `da-reader:${daReader.scheme}`;

  const ensureCaptured = async (
    headerHash: string,
    options?: RetainedDaPayloadFetchOptions,
    retain?: Retain,
  ) => {
    let payload = captured.get(headerHash);
    if (
      payload !== undefined &&
      options?.verifyPayload !== undefined &&
      !(await options.verifyPayload(payload.payloadEnvelopeCbor)).ok
    ) {
      payload = undefined;
    }
    if (payload && retain) {
      const copy = Buffer.from(payload.payloadEnvelopeCbor);
      await SDK.decodeDaBlockView(copy, retain);
      return { ...payload, payloadEnvelopeCbor: copy };
    }
    if (payload === undefined) {
      if (daReader !== undefined) {
        if (availability === undefined) {
          throw new Error(
            `DaReader(${daReader.scheme}) requires availability.binding(headerHash) to supply da_commitment`,
          );
        }
        const { daCommitment, availabilityChallenge } =
          await availability.binding(headerHash);
        let verified: Awaited<ReturnType<DaReader["fetch"]>>;
        try {
          verified = await daReader.fetch({
            headerHash,
            daCommitment: Buffer.from(daCommitment, "hex"),
            challengeStatus: toDaChallengeStatus(availabilityChallenge),
          });
        } catch (error) {
          if (isDaError(error) && error.retryable) {
            throw new RetainedDaPayloadUnavailableError(
              headerHash,
              error.message,
              "unreachable",
            );
          }
          throw error;
        }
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
            sourceId: `${readerSourceId}/${verified.source}`,
            grade: "security",
          },
          sourceId: readerSourceId,
          sourcePeerId: verified.source,
          payloadEnvelopeCbor: verified.payloadEnvelopeCbor,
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
        payload = await fetchRetainedDaPayloadByHeaderHash(
          {
            headerHash,
            sources,
            ...(retries === undefined ? {} : { retries }),
            ...(verifyPayload === undefined ? {} : { verifyPayload }),
          },
          retain,
        );
      }
      // The classifier takes the decoded bytes. Keep a separate snapshot
      // for subsequent reads, including callers that mutate their copy.
      captured.set(
        headerHash,
        retain
          ? {
              ...payload,
              payloadEnvelopeCbor: Buffer.from(payload.payloadEnvelopeCbor),
            }
          : payload,
      );
    }
    return payload;
  };

  const source: RetainedDaPayloadSource = {
    sourceId: readerSourceId,
    fetchPayloadByHeaderHash: async (headerHash, options) => {
      try {
        const payload = await ensureCaptured(headerHash, options);
        return {
          ...payload,
          ok: true,
          payloadEnvelopeCbor: Buffer.from(payload.payloadEnvelopeCbor),
        };
      } catch (error) {
        if (
          daReader !== undefined &&
          isRetainedDaPayloadUnavailableError(error)
        ) {
          return {
            ok: false,
            sourceId: readerSourceId,
            attempts: [
              {
                sourceId: readerSourceId,
                sourcePeerId: daReader.scheme,
                protocol: DaRequestResponseProtocol.manifestByHeader,
                status: "transport_error",
                detail: error.message,
              },
            ],
          };
        }
        throw error;
      }
    },
  };
  if (!daReader)
    committeeCaptures.set(source, (hash, retain) =>
      ensureCaptured(hash, undefined, retain),
    );
  if (
    daReader !== undefined ||
    (sources.length > 0 && sources.every(isPublicRetainedDaSource))
  ) {
    publicReplaySources.add(source);
  }
  return {
    sources: [source],
    payloadAt: async (headerHash) =>
      SDK.decodeDaBlockView(
        (await ensureCaptured(headerHash)).payloadEnvelopeCbor,
      ),
    envelopeAt: (headerHash) => {
      const payload = captured.get(headerHash);
      return payload && Buffer.from(payload.payloadEnvelopeCbor);
    },
  };
};
