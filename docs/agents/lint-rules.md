# Lint rules

The `demo` workspace loads a local ESLint plugin,
`demo/scripts/lib/eslint-plugin-midgard/`. `pnpm --dir demo run lint` runs it
and so does CI. Each failure message says how to fix the code, and the comment
at the top of each file in its `rules/` directory says what the rule cannot
see.

`baseline.json` in the plugin directory lists violations that are allowed to
stay, by rule and file, each with a reason.

- Fix a new violation. Add a baseline entry by hand only when the site is
  correct as written, and say why in its `reason`.
- When a listed line no longer occurs, the lint fails until its entry is gone.
  From `demo/`, run `node scripts/lib/eslint-plugin-midgard/prune-baseline.mjs`.
- A new rule needs fixtures under the plugin's `fixtures/` directory with
  `// ruleid:` and `// ok:` cases.
- The baselined `localeCompare` calls are not a cleanup task: some of them may
  feed digests, and changing their order would then change consensus bytes.
