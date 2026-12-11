import {
  type BlobRequestOutcome,
  BlobRequestRules,
  type BlobRequestStep,
} from "../../src/net/blob-request-rules.js";

/** A 32-byte blob id that ends with `blob`. */
export const blobId = (blob: number): Buffer => {
  const id = Buffer.alloc(32);
  id.writeUInt32BE(blob, 28);
  return id;
};

const blobOf = (id: Uint8Array): number => Buffer.from(id).readUInt32BE(28);

/** Blobs `from` to `from + count - 1`. */
export const blobs = (from: number, count: number): number[] =>
  Array.from({ length: count }, (_, offset) => from + offset);

/** What one event called for, with requests named "peer blob". */
export type Seen = {
  readonly starts: readonly string[];
  readonly aborts: readonly string[];
  readonly announces: readonly (readonly [string, readonly number[]])[];
  readonly wakeAt: number | undefined;
};

/** Drives the rules with blobs named by number, and keeps the requests they
 * have open by name. Time is whatever each call says; it defaults to 0. */
export const rulesDriver = () => {
  const rules = new BlobRequestRules();
  const open = new Map<string, number>();
  const seen = (step: BlobRequestStep): Seen => {
    const starts: string[] = [];
    const aborts: string[] = [];
    const announces: [string, number[]][] = [];
    for (const action of step.actions) {
      if (action.kind === "start") {
        const name = `${action.peer} ${blobOf(action.blobId).toString()}`;
        open.set(name, action.request);
        starts.push(name);
      } else if (action.kind === "abort") {
        const name = [...open].find(([, id]) => id === action.request)![0];
        open.delete(name);
        aborts.push(name);
      } else {
        announces.push([action.peer, action.blobIds.map(blobOf)]);
      }
    }
    return { starts, aborts, announces, wakeAt: step.wakeAt };
  };
  return {
    rules,
    /** The open requests. */
    open: () => [...open.keys()].sort(),
    /** The request number of an open request. */
    request: (name: string) => open.get(name)!,
    connect: (peer: string, now = 0, held: readonly number[] = []) =>
      seen(rules.connected(peer, held.map(blobId), now)),
    disconnect: (peer: string, now = 0) => seen(rules.disconnected(peer, now)),
    announce: (peer: string, announced: readonly number[], now = 0) =>
      seen(rules.announced(peer, announced.map(blobId), now)),
    want: (blob: number, manifestOrder?: number, now = 0) =>
      seen(rules.want(blobId(blob), manifestOrder, now)),
    unwant: (blob: number, now = 0) => seen(rules.unwant(blobId(blob), now)),
    end: (name: string, outcome: BlobRequestOutcome, now = 0) => {
      const request = open.get(name);
      if (request === undefined) {
        throw new Error(`no open request ${name}`);
      }
      open.delete(name);
      return seen(rules.ended(request, outcome, now));
    },
    /** Ends a request by number, open or not. */
    endRequest: (request: number, outcome: BlobRequestOutcome, now = 0) =>
      seen(rules.ended(request, outcome, now)),
    written: (blob: number, now = 0) => seen(rules.written(blobId(blob), now)),
    checked: (blob: number, now = 0) => seen(rules.checked(blobId(blob), now)),
    tick: (now: number) => seen(rules.tick(now)),
    releaseManifestPlace: (peer: string, now = 0) =>
      seen(rules.releaseManifestPlace(peer, now)),
  };
};

/** Wants each blob and has `peer` announce them all. */
export const wantAt = (
  driver: ReturnType<typeof rulesDriver>,
  peer: string,
  wanted: readonly number[],
  now = 0,
): Seen => {
  for (const blob of wanted) {
    driver.want(blob, undefined, now);
  }
  return driver.announce(peer, wanted, now);
};
