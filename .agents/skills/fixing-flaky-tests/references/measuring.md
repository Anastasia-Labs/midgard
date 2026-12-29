# Measuring a failure rate

## From CI

A workflow's result is not a step's. This prints one step's result for recent runs:

```sh
STEP='Test Midgard node'
for id in $(gh run list -R Anastasia-Labs/midgard --workflow midgard-node-ci.yml -L 30 --json databaseId --jq '.[].databaseId'); do
  gh run view "$id" -R Anastasia-Labs/midgard --json jobs,headSha,attempt \
    --jq ".headSha[0:9] as \$sha | .attempt as \$a | .jobs[].steps[] | select(.name == \"$STEP\") | \"$id \\(\$sha) attempt=\\(\$a) \\(.conclusion)\""
done
```

Step names are in `.github/workflows/*.yml`.

- `skipped` means the step never ran. Leave it out of the count.
- The same commit failing and then passing is the strongest evidence of a flake.
- Many failures in a row across different commits is a regression. Find the first one.

Find the failing test in a run:

```sh
gh run view <run-id> -R Anastasia-Labs/midgard --log-failed | grep -nE ' FAIL |AssertionError|Error:' | head -40
```

A worker crash or a job timeout names no test, but it counts.

## Locally

```sh
node .agents/skills/fixing-flaky-tests/scripts/rerun.mjs --times 20 --timeout-s 900 -- \
  node scripts/contrib.mjs test --package mg-sequencer --file tests/<file>.test.ts
```

Run the command once by hand first and check that it runs the test you mean. To copy
CI's settings, set `CI=true` and, for `midgard-fault-proofs`,
`MIDGARD_FAULT_PROOF_FORKS=2`. For a timing failure, note the machine's load
(`uptime`, `nproc`) with the rate.
