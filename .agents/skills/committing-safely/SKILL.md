---
name: committing-safely
description: Commit exactly your own files, with a script for a checkout that several sessions share. Use when about to commit or push while the tree or index holds changes that are not yours, when committing only some hunks of a file, or when a commit took in or lost someone else's changes.
---

# Committing safely

**In a worktree you own**, use plain Git: `git add <paths>`, `git commit`. Name the
paths; `git add -A` also takes scratch files and build output.

**In a checkout other sessions share**, the index and many of the changed files belong
to someone else. Use the script. It commits the named paths and leaves everything else
as it was:

```bash
node .agents/skills/committing-safely/scripts/commit-paths.mjs \
  -m "Imperative subject line" -m "Why the change exists." \
  -- path/one.ts path/two.hs
```

- `--patch <file>` commits only the hunks in a diff. Make it with
  `git diff HEAD -- <file> > mine.patch` and delete the hunks that are not yours.
- `--dry-run` shows what would be committed.
- It works on the repository of the current directory.
- For a rename, name both the old and the new path. For a deletion, name the deleted
  path.
- It runs no hooks. It checks formatting itself but does not run ESLint, so run
  `pnpm --dir demo exec eslint --fix <files>` on changed TypeScript first.
- When it refuses, nothing was committed and the message says why. Exit 3 means it
  could not check the formatting. Exit 4 means the commit exists but the index still
  needs the command it prints.

Afterwards `git show --stat HEAD` must list only your paths.

## Rules

- Never build a delete command from `git status` output. Its lines carry prefixes and
  rename arrows, so `rm` gets the wrong names. Use
  `git ls-files --others --exclude-standard`, read the list, then delete by path.
- `onchain/plutarch/plutus.json` is build output. It is never committed.
- The subject is an imperative sentence without a `type:` prefix or a final period. The
  body says what was wrong and why this fixes it.
- Commits and pull requests carry no tool attribution or co-author trailer.
- Push only when asked, and never to `main`.

When a commit took in or lost something, read
[references/recovery.md](references/recovery.md).
