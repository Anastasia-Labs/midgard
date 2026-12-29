# Verification

**While working**, run the tests your change reaches:
`node scripts/contrib.mjs test --package NAME --changed HEAD` ([contrib.md](contrib.md)),
or for Plutarch the module's own tests. Do not rerun a suite that passed and
that nothing since could have changed.

**On push**, a hook type-checks and tests the packages the push affects, for at
most five minutes. It stops the push only for a defect it found, and names what
it left to CI. A test that fails and then passes is reported as flaky; fix it or
say so.

**CI** decides. Wait for it with the `debugging-ci-failures` skill, which reads
every required job of the pushed commit. A cancelled run is not a pass.

`node scripts/preflight.mjs --run ID` runs one CI check locally, and
`node scripts/preflight.mjs --full --list` prints every ID.

Neither runs a live node. After a change to a service, its stores or its startup,
also run a devnet (`running-the-devnet` skill).

Say what you ran and what you did not.
