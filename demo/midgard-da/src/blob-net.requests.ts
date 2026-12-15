import { computeHash28 } from "@al-ft/midgard-core/codec/hash";
import {
  DA_PEER_MAX_REQUESTS_IN_FLIGHT,
  daBlobId,
  DaBlobProtocol,
  daBlobProtocolId,
  DaWireError,
} from "@al-ft/midgard-core/da-blob";
import {
  DaBlobProtocolFrames,
  type DaBlockManifest,
  decodeDaBlobByIdRequest,
  decodeDaManifestByHeaderRequest,
  decodeDaManifestByHeaderResponse,
  encodeDaBlobByIdRequest,
  encodeDaBlobByIdResponse,
  encodeDaManifestByHeaderRequest,
  encodeDaManifestByHeaderResponse,
} from "@al-ft/midgard-core/da-messages";
import {
  decodeDaStreamFrames,
  readSingleDaStreamFrame,
  writeDaStreamFrame,
} from "@al-ft/midgard-core/da-stream-codec";
import type { Connection, Libp2p, PeerId } from "@libp2p/interface";

type Frame = { readonly maxFrameBytes: number; readonly allowEmpty: boolean };

export type DaProtocolHost = Pick<Libp2p, "handle" | "unhandle">;

/** What a `blob-by-id` request ended with, other than an error. Wrong bytes
 * means the response does not hash to the id or declared more bytes than a
 * blob may have. */
export type DaBlobResponse =
  | { readonly status: "found"; readonly blob: Buffer }
  | { readonly status: "not_found" }
  | { readonly status: "wrong_bytes" };

/** What a `manifest-by-header` request ended with, other than an error.
 * Wrong bytes means the response does not decode as a manifest, or its
 * header does not hash to the requested header hash. */
export type DaManifestResponse =
  | {
      readonly status: "found";
      readonly manifest: DaBlockManifest;
      readonly bytes: Buffer;
    }
  | { readonly status: "not_found" }
  | { readonly status: "wrong_bytes" };

const serve = async <T>(
  node: DaProtocolHost,
  protocol: string,
  request: Frame,
  decodeRequest: (payload: Uint8Array) => T,
  response: Frame,
  respond: (request: T, peer: PeerId) => Promise<Uint8Array>,
  onSent?: (bytes: number) => void,
): Promise<() => Promise<void>> => {
  // A malformed request throws out of the handler, and libp2p then resets
  // the stream: the requester gets no response.
  await node.handle(
    protocol,
    async (stream, connection) => {
      const asked = decodeRequest(
        await readSingleDaStreamFrame(stream, request),
      );
      const reply = await respond(asked, connection.remotePeer);
      await writeDaStreamFrame(stream, reply, {
        ...response,
        close: true,
      });
      onSent?.(reply.byteLength);
    },
    { maxInboundStreams: DA_PEER_MAX_REQUESTS_IN_FLIGHT },
  );
  return () => node.unhandle(protocol);
};

/** Answers `blob-by-id`; `lookup` gives the blob's bytes, or `undefined`
 * for `not_found`, and learns which peer asked. Resolves with a function
 * that stops serving. */
export const serveDaBlobById = (
  node: DaProtocolHost,
  deploymentFingerprint: string | Uint8Array,
  lookup: (blobId: Buffer, peer: PeerId) => Promise<Uint8Array | undefined>,
  onSent?: (bytes: number) => void,
): Promise<() => Promise<void>> =>
  serve(
    node,
    daBlobProtocolId(deploymentFingerprint, DaBlobProtocol.blobById),
    DaBlobProtocolFrames.blobByIdRequest,
    decodeDaBlobByIdRequest,
    DaBlobProtocolFrames.blobByIdResponse,
    async (blobId, peer) => {
      const blob = await lookup(blobId, peer);
      return encodeDaBlobByIdResponse(
        blob === undefined
          ? { status: "not_found" }
          : { status: "found", value: blob },
      );
    },
    onSent,
  );

/** Answers `manifest-by-header`; `lookup` gives the encoded manifest held
 * for the header hash, or `undefined` for `not_found`, and learns which peer
 * asked. Resolves with a function that stops serving. */
export const serveDaManifestByHeader = (
  node: DaProtocolHost,
  deploymentFingerprint: string | Uint8Array,
  lookup: (headerHash: Buffer, peer: PeerId) => Promise<Uint8Array | undefined>,
): Promise<() => Promise<void>> =>
  serve(
    node,
    daBlobProtocolId(deploymentFingerprint, DaBlobProtocol.manifestByHeader),
    DaBlobProtocolFrames.manifestByHeaderRequest,
    decodeDaManifestByHeaderRequest,
    DaBlobProtocolFrames.manifestByHeaderResponse,
    async (headerHash, peer) =>
      (await lookup(headerHash, peer)) ??
      encodeDaManifestByHeaderResponse({ status: "not_found" }),
  );

const OVER_LIMIT = Symbol("over limit");

/**
 * Sends one request frame on a new stream and reads the first response
 * frame, or `OVER_LIMIT` when the response's length prefix exceeds the
 * frame limit; nothing past the prefix is read. A stream that ends before a
 * whole frame, a reset, a failed write and an abort of `signal` reject.
 */
const exchange = async (
  connection: Connection,
  protocol: string,
  request: Uint8Array,
  requestFrame: Frame,
  responseFrame: Frame,
  signal: AbortSignal,
): Promise<Buffer | typeof OVER_LIMIT> => {
  const stream = await connection.newStream(protocol, { signal });
  const abort = () => {
    stream.abort(signal.reason as Error);
  };
  signal.addEventListener("abort", abort, { once: true });
  if (signal.aborted) {
    abort();
  }
  // The decoder throws both for a frame over the limit and for a stream that
  // failed or ended early; the source records which of the last two
  // happened, so a throw while it is still open is the limit.
  let source: "open" | "ended" | "failed" = "open";
  async function* chunks() {
    try {
      yield* stream;
      source = "ended";
    } catch (error) {
      source = "failed";
      throw error;
    }
  }
  const frames = decodeDaStreamFrames(chunks(), responseFrame);
  const firstFrame = async () => {
    try {
      const next = await frames.next();
      if (next.done === true) {
        throw new Error(`${protocol} stream ended without a response`);
      }
      return next.value;
    } catch (error) {
      if (source === "open") {
        return OVER_LIMIT;
      }
      throw error;
    }
  };
  try {
    const [, response] = await Promise.all([
      writeDaStreamFrame(stream, request, { ...requestFrame, close: true }),
      firstFrame(),
    ]);
    return response;
  } finally {
    signal.removeEventListener("abort", abort);
    // Only the first frame is read, so a stream the server has not closed
    // is reset rather than left holding a slot.
    if (stream.status === "open") {
      stream.abort(new Error(`${protocol} response read`));
    }
  }
};

/** Requests a blob over an open connection. It never dials and sets no
 * timeout of its own: `signal` ends it. */
export const requestDaBlob = async (
  connection: Connection,
  deploymentFingerprint: string | Uint8Array,
  blobId: Uint8Array,
  signal: AbortSignal,
): Promise<DaBlobResponse> => {
  const response = await exchange(
    connection,
    daBlobProtocolId(deploymentFingerprint, DaBlobProtocol.blobById),
    encodeDaBlobByIdRequest(blobId),
    DaBlobProtocolFrames.blobByIdRequest,
    DaBlobProtocolFrames.blobByIdResponse,
    signal,
  );
  if (response === OVER_LIMIT) {
    return { status: "wrong_bytes" };
  }
  return verifyDaBlobResponse(response, blobId);
};

export const verifyDaBlobResponse = (
  response: Buffer,
  blobId: Uint8Array,
): DaBlobResponse => {
  if (response.length === 0) {
    return { status: "not_found" };
  }
  return daBlobId(response).equals(blobId)
    ? { status: "found", blob: response }
    : { status: "wrong_bytes" };
};

/** Requests the manifest held for a header hash over an open connection.
 * It never dials and sets no timeout of its own: `signal` ends it. */
export const requestDaManifest = async (
  connection: Connection,
  deploymentFingerprint: string | Uint8Array,
  headerHash: Uint8Array,
  signal: AbortSignal,
): Promise<DaManifestResponse> => {
  const response = await exchange(
    connection,
    daBlobProtocolId(deploymentFingerprint, DaBlobProtocol.manifestByHeader),
    encodeDaManifestByHeaderRequest(headerHash),
    DaBlobProtocolFrames.manifestByHeaderRequest,
    DaBlobProtocolFrames.manifestByHeaderResponse,
    signal,
  );
  if (response === OVER_LIMIT) {
    return { status: "wrong_bytes" };
  }
  return verifyDaManifestResponse(response, headerHash);
};

export const verifyDaManifestResponse = (
  response: Buffer,
  headerHash: Uint8Array,
): DaManifestResponse => {
  const decoded = decodeManifestResponse(response);
  if (decoded === undefined) {
    return { status: "wrong_bytes" };
  }
  if (decoded.status === "not_found") {
    return decoded;
  }
  return computeHash28(decoded.value.header).equals(headerHash)
    ? { status: "found", manifest: decoded.value, bytes: response }
    : { status: "wrong_bytes" };
};

const decodeManifestResponse = (payload: Buffer) => {
  try {
    return decodeDaManifestByHeaderResponse(payload);
  } catch (error) {
    if (error instanceof DaWireError) {
      return undefined;
    }
    throw error;
  }
};
