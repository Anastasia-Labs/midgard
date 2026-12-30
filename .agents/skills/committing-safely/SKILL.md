---
name: committing-safely
description: Commit exactly your own files in a checkout that several sessions share. Use when about to commit while the tree or index holds changes that are not yours, when committing only some hunks of a file, or when a commit took in or lost someone else's changes.
---

# Committing safely

In a worktree you own, use plain Git and name the paths. In a checkout other sessions
share, use the script. It commits the named paths and leaves everything else as it was:

```bash
node .agents/skills/committing-safely/scripts/commit-paths.mjs \
  -m "Imperative subject line" -m "Why the change exists." \
  -- path/one.ts path/two.hs
```

- `--patch <file>` commits only the hunks in a diff: `git diff HEAD -- <file> >
mine.patch`, then delete the hunks that are not yours. `--dry-run` shows the result.
- Name both paths of a rename.
- It works on the repository of the current directory, runs no hooks, checks formatting
  and does not lint.
- When it refuses, nothing was committed and the message says why. Exit 4 means the
  commit exists and the index still needs the command it prints.

Rules:

- Never build a delete command from `git status` output; its lines carry prefixes and
  rename arrows.
- Never run `git reset` during a merge: the commit loses its second parent.
- Commits and pull requests carry no tool attribution or co-author trailer.
- Push only when asked, and never to `main`.

If a commit took in someone else's files and is not pushed, `git reset --soft HEAD^`
undoes it without touching the working tree. If it is pushed, do not rewrite it; report
it.
