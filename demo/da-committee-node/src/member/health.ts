import type { LandingComparison } from "../l1/landing.js";
import type { CommitteeMember, MemberRejections } from "./committee-member.js";

/** What a member's operator watches, read from the objects that keep it. */
export type MemberHealth = {
  /** Headers that landed and the member does not hold as they landed, and
   * whether the landing comparison stopped because that list is full. */
  readonly unheldHeaders: {
    readonly count: number;
    readonly comparisonStopped: boolean;
  };
  /** The header hash of the last attestation seen on the topic from each
   * signer index. */
  readonly lastAttestations: ReadonlyMap<number, Buffer>;
  /** The blocks the member refused since it started, at the per-header
   * check or in its accounting, and the reason of the last. */
  readonly rejectedBlocks: MemberRejections;
  /** The blocks the member stored with its signature since it started. */
  readonly signedBlocks: number;
};

/** The member's health now. It keeps nothing of its own. */
export const memberHealth = (
  landing: Pick<LandingComparison, "wantedCount" | "listFull">,
  member: Pick<
    CommitteeMember,
    "lastAttestations" | "rejections" | "signedBlocks"
  >,
): MemberHealth => ({
  unheldHeaders: {
    count: landing.wantedCount,
    comparisonStopped: landing.listFull,
  },
  lastAttestations: member.lastAttestations,
  rejectedBlocks: member.rejections,
  signedBlocks: member.signedBlocks,
});
