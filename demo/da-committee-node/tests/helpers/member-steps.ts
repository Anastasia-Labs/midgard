// Waits on a committee member's chain of block steps.
import type { CommitteeMember } from "../../src/member/committee-member.js";
import type { RunningMember } from "./committee-members.js";
import { notify, until } from "./member-network-waits.js";

/** Resolves once the block steps queued on `member` so far have run. */
export const untilStepsRan = async (member: CommitteeMember): Promise<void> => {
  let ran = false;
  member.runBlockStep(() => {
    ran = true;
    notify();
    return Promise.resolve();
  });
  await until(() => ran);
};

/** Resolves once the member's per-header check of a block has ended, after
 * the builder had answered `answered` requests: the check asks the builder
 * first, and the member's block steps run one at a time. */
export const untilHeaderChecked = async (
  running: RunningMember,
  answered: number,
): Promise<void> => {
  await until(() => running.seat.builder.answered() > answered);
  await untilStepsRan(running.member);
};
