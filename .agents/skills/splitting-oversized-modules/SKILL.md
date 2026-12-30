---
name: splitting-oversized-modules
description: Split a large Midgard TypeScript or Plutarch file into modules without changing behaviour, and prove that nothing changed. Use when a file is over the size limit or does several jobs, when moving declarations between files or packages, or to show that a contract refactor left every validator hash the same.
---

# Splitting oversized modules

A product source file under `demo` may have at most 1,000 lines of code (ESLint `midgard/max-code-lines`), not counting
blank lines, comments, tests or generated files. Below that, split only when a file does
more than one job. Never trim lines to fit, and never cut a file into pieces that only
make sense together.

A split only moves declarations, and it is its own commit, before any change in
behaviour. If a function body has to change to allow it, do that as a separate change.

**TypeScript**

1. `git grep -n -F -e '<old path without extension>' -e '<basename>'` finds what names
   the file: imports, `exports` in `package.json`, `tsup` entries, CI path filters and
   docs. When many files import it, keep an `index.ts` there that re-exports.
2. Move the declarations. Paths built from `import.meta.url` change depth, and a
   top-level side effect now runs when its new module loads.
3. Prove it, then run the package's typecheck, lint and tests:

   ```bash
   node .agents/skills/splitting-oversized-modules/scripts/verify-pure-move.mjs \
     --before HEAD:<old path> --after <new directory> [--after <old path>]
   ```

   Exit 1 names each declaration that differs. Undo it, or explain it in the commit.

`demo/mg-challenger` imports nothing from `mg-sequencer`, `midgard-node-tools` or
`da-committee-node`, because it checks the operator independently. Code both need goes in
a shared package.

**Plutarch**

Move code under `onchain/plutarch/src/Midgard/`, list the modules in
`midgard-plutarch.cabal` and leave validator titles alone. Build the blueprint before
and after with the same profile, and compare. This proves any refactor that should not
change behaviour:

```bash
node .agents/skills/splitting-oversized-modules/scripts/compare-blueprint-hashes.mjs \
  before.json after.json
```

A generated file is split by changing its generator.
