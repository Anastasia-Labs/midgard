# Verification

**While working**, run the tests your change reaches:
`node scripts/contrib.mjs test --package NAME --changed HEAD` ([contrib.md](contrib.md)),
or for Plutarch the module's own tests. Do not rerun a suite that passed and
that nothing since could have changed.

**On push**, a hook type-checks and tests the packages the push affects, for at
most 100 seconds. It stops the push only for a defect it found, and names what
it left to CI. A test that fails and then passes is reported as flaky; fix it or
say so.

**CI** decides. Wait for it with the `debugging-ci-failures` skill, which reads
every required job of the pushed commit. A cancelled run is not a pass.

`node scripts/preflight.mjs --run ID` runs one CI check locally, and
`node scripts/preflight.mjs --full --list` prints every ID.

After changing a validator parameter or deployment profile, also run
`pnpm --dir demo deployment:check preprod-testing`. After changing how L1 transactions
are built, funded or timed, run `test:tx-prep:sdk`, `:node` and `:emulator` with
`pnpm --dir demo run`.

None of this runs a live node. After a change to a service, its stores or its startup,
also run a devnet (`running-the-devnet` skill).

For RAM-bounded local verification (workspace suites, static/native checks,
selected preflight checks, Plutarch tests when `cabal` is on `PATH`, an
overlapping live devnet smoke run, and the uncontended fast benchmarks), run
`make verify-pr` (`node scripts/verify-pr.mjs --mode quick|pre-pr|release`,
`--dry-run`). Run `make bench-fast` (`pnpm --dir demo run bench:fast`) for the
fast benchmarks alone.

Say what you ran and what you did not.
