# Failure classes in Midgard CI

Read this when a failing step's log does not obviously match a row of the
classification table in [SKILL.md](../SKILL.md), when you need the exact log
text a class produces, or when you want to count the classes over recent runs.

## Counting failures by class

Read-only, from the repository root of any clone:

```bash
REPO=Anastasia-Labs/midgard
for wf in plutarch-ci.yml midgard-node-ci.yml; do
  gh run list -R "$REPO" --workflow "$wf" --status failure --limit 60 \
    --json databaseId --jq '.[].databaseId' > "ids-$wf.txt"
done
# Failing job and step per run:
while read -r id; do
  gh run view "$id" -R "$REPO" --json jobs \
    --jq '.jobs[] | select(.conclusion == "failure") | .steps[] | select(.conclusion == "failure") | .name'
done < ids-midgard-node-ci.yml.txt | sort | uniq -c | sort -rn
# Log of the failing job only:
gh run view <id> -R "$REPO" --log-failed > <id>.log
```

Count each run once, by the log of its first failing step, and date the count.

`--log-failed` prints every step of the failed job, not only the failing step,
and labels each line `UNKNOWN STEP`. The failing step's output is the text
between the last `##[group]Run ` before the first `##[error]` and that
`##[error]` line. Search there, not the whole file: earlier steps print
passing test names such as "rejects the same commitment mismatch", which match
naive `mismatch|drift|error` greps.

## Plutarch CI

**Deployment profile drift.** Step `Check deployment profiles` in
`plutarch-ci.yml` runs `pnpm --dir demo deployment:check preprod-testing` and
the profile tests. A failure means `onchain/plutarch/src/Midgard/Env/Profiles.hs`
or `demo/midgard-core/src/generated-deployment-profiles.ts` drifted from
`config/deployments/*.yaml` or `config/deployments/plutarch-pins.json`.

**Plutarch test failure.** Step `Build and run Plutarch tests` runs
`cabal build all && cabal test midgard-tests`. Search the failing step's log
for `FAIL` lines to locate the tasty test path and reproduce it inside
`nix develop ./onchain/plutarch`.

**Verifier pin or blueprint export drift.** Step
`Verify pure-Plutarch pins and blueprint export` runs
`scripts/preflight/plutarch-build-check.mjs` and diffs
`config/deployments/plutarch-pins.json` against `midgard-export --print-pins`.
If the verifier change is intended, refresh pins with
`node scripts/update-plutarch-pins.mjs` and regenerate deployment profiles.

## Midgard Node CI

**Generated profile doc stale.** Step `Check canonical V1 profile
documentation`. Signal, from
`demo/midgard-core/scripts/sync-consensus-profile-doc-v1.mjs`:

```text
Error: docs/consensus-profile-v1.md is stale; run the profile documentation sync command
```

**Golden drift.** Any `Check … golden vectors` step. Signal, from
`goldenChannelEmitter` in `demo/midgard-core/scripts/golden-channel.mjs`:

```text
Error: stale generated artifact: demo/midgard-sdk/tests/fixtures/da-commitment-v1.generated.json
```

The path names the artifact the generator would rewrite.

**Test assertion.** Vitest `AssertionError`, for example `expected
[ 'doubleSpend', …(27) ] to deeply equal [ 'doubleSpend', …(24) ]`: the list
grew by three entries and the pinned expectation did not. Whether the code or
the expectation is wrong is the verdict to earn.

**Missing blueprint.** A job that reads the blueprint without the artifact
from the `Testnet blueprint` job fails with:

```text
Error: ENOENT: no such file or directory, open '/home/runner/work/midgard/midgard/onchain/plutarch/plutus.json'
```

## Lint and typecheck

**Lint.** ESLint prints `<line>:<col>  error  <message>  <rule>`, for example
`2:1  error  Run autofix to sort these imports!  simple-import-sort/imports`.

**Typecheck.** `error TS…` lines, for example
`error TS2307: Cannot find module '@al-ft/midgard-sdk'` when a workspace
dependency was not built first.

## Infrastructure

An infrastructure verdict needs direct evidence in the log: a service
container failure, a runner shutdown or lost-communication message, an
exit-137 kill or an out-of-disk message. Without one, it is not the
explanation for a red run.
