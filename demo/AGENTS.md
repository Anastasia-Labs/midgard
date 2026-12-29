# TypeScript Workspace

These rules apply to the packages under `demo`. Paths below are relative to the
repository root.

## Package Boundaries

- Import workspace packages by name (`@al-ft/midgard-core/hex`), never through
  `../<package>/src` or `dist`. A missing subpath needs a workspace dependency
  and an `exports` entry.
- The operator binary (`demo/mg-sequencer/src/index.ts`) registers only
  commands that operate a node. Test, demo, benchmark and acceptance commands
  belong in `demo/midgard-node-tools`, which has its own binary.
- `mg-sequencer/<subpath>` exports are source, not built modules: keep
  consumers reading the source when you change that boundary.
- A message that crosses a process (worker payload, lease owner, native
  protocol) has one constructor and one parser, in the shared module both sides
  import, for example `@al-ft/midgard-core/commit-lease-owner`.
- A source test does not verify a compiled entrypoint, worker or subprocess.
  When you change one, run `node scripts/contrib.mjs boundary --package <name>`
  or a test that starts the built program.

## When Relevant

- Focused tests, builds, generated files and worktrees: `docs/agents/contrib.md`.
- Building, evaluating or submitting an L1 transaction:
  `docs/agents/transaction-finalization.md`.
- A `midgard/*` lint failure or a baseline change: `docs/agents/lint-rules.md`.
- Starting or configuring a local devnet: the `running-the-devnet` skill.
- Live Preprod acceptance, deployment or recovery: the
  `midgard-e2e-acceptance` skill.
