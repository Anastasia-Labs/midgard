export type WorktreeIdentity = {
  readonly root: string;
  readonly isMainCheckout: boolean;
  readonly slug: string;
  readonly hash: string;
};
export function worktreeIdentity(root?: string): WorktreeIdentity;
export function testDatabasePrefix(
  family: string,
  identity?: WorktreeIdentity,
): string;
export function hostPortOffset(identity?: WorktreeIdentity): number;
