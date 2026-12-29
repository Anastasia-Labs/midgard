---
name: splitting-oversized-modules
description: Split a large Midgard TypeScript or Plutarch file into smaller modules without changing behaviour, and prove that nothing changed. Use when a file is over the size limit or too large to work in, when moving declarations between files or packages, or to show that a contract refactor left every validator hash the same.
---

# Splitting oversized modules

A product source file under `demo` may have at most 1,000 lines of code. Blank lines and
comments do not count. Tests and generated files are exempt, and there is no list of
exceptions.

Below the limit, size alone is no reason to split. Split when the file holds things that
change for different reasons and the split makes them easier to read. Cutting a file in
pieces that only make sense together, or trimming lines to fit, makes it worse.

A split moves declarations and changes nothing else, so a tool can prove it. Make it its
own commit, before any change in behaviour. Then a reviewer does not have to read the
moved lines.

## TypeScript

1. Find what names the file by path. Ordinary imports are the easy part;
   [references/typescript-split.md](references/typescript-split.md) lists the rest.

   ```bash
   git grep -n -F -e '<old path without extension>' -e '<old basename>'
   ```

2. Move the declarations. Export a private helper from the module that owns it. When
   many files import the old path, keep an `index.ts` there that re-exports.
3. Prove it:

   ```bash
   node .agents/skills/splitting-oversized-modules/scripts/verify-pure-move.mjs \
     --before HEAD:<old path> --after <new directory> [--after <old path>]
   ```

   Exit 0 means every declaration is the same. Exit 1 names each one that differs. Undo
   it, or name it in the commit message when it is needed, such as a relative path whose
   depth changed. Exit 3 means it could not look.

4. Run the package's typecheck, lint and tests. The script compares declarations; it
   does not see which module an import now resolves to.

## Plutarch

Move code into modules under `onchain/plutarch/src/Midgard/`, list them in
`midgard-plutarch.cabal`, and leave the exported validator titles alone. Build the
blueprint before and after with the same deployment profile, keep a copy of each, and
compare:

```bash
node .agents/skills/splitting-oversized-modules/scripts/compare-blueprint-hashes.mjs \
  before.json after.json
```

Exit 0 means every validator is identical. This works for any contract refactor that
should not change behaviour, not only for splits.

## Before you start

- A generated file is split by changing its generator.
- If someone else is changing the file, wait or agree on it first. The split turns their
  work into conflicts.
- If a function body has to change to make the split possible, it is not a pure move. Do
  it as a separate change.
