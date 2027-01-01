# Contributor commands

`node scripts/contrib.mjs` prepares what a command needs (dists, blueprint,
native programs, the test Postgres), runs it, and prints a short result with
the path of the full log. Run it with `--help` for every flag. It works from
any directory of a checkout.

`--package` takes a `demo` package by directory or package name. Set
`MIDGARD_CONTRIB_VERBOSE=1` to stream the child output, and `--output FILE` to
save the full JSON result.

| Exit | Meaning                                                       |
| ---- | ------------------------------------------------------------- |
| 0    | It ran and passed.                                            |
| 1    | It failed, or could not run; the message says which.          |
| 2    | The command line was wrong; nothing ran.                      |
| 3    | It ran but some selected tests were skipped. Not a full pass. |
| 4    | A named test file was not run. Not a pass.                    |

## Tests

```sh
node scripts/contrib.mjs test --package mg-sequencer --file tests/database.test.ts
node scripts/contrib.mjs test --package mg-sequencer --changed HEAD
node scripts/contrib.mjs test --package midgard-fault-proofs --tier fast
```

- `--file` (repeatable) runs named files, given from the package or the
  repository root; `--name REGEX` runs matching tests, and neither runs the whole
  package.
- `--changed REF` runs the test files that import something changed since `REF`;
  `HEAD` means uncommitted work. It follows static imports only, so it misses a
  test that reads the changed file (a blueprint, a fixture) at run time.
- `--tier fast` runs files under a minute, in the packages that record file
  times; `--tier slow` runs the rest.
- `--maxWorkers N` limits memory. `--seed N` repeats a file order that failed.
- `--config FILE`, with `--file`, selects another Vitest configuration. When a
  named file belongs to a different configuration or script, it is reported as
  `SKIPPED` with the command that runs it.
- `--source-only` skips the builds, for a suite that starts no built program.

Each run gets its own databases and drops them at the end. Watcher tests refuse
a checkout under `/tmp`.

### When a test does not start

Run `node scripts/contrib.mjs worktree setup` once in a new worktree. After that,
`node scripts/doctor.mjs` checks the machine and prints a fix under each problem.

- `ECONNREFUSED 127.0.0.1:5433`, or `No test files found`: run
  `bash scripts/start-test-postgres.sh start`. All checkouts share this server, so do
  not stop one you did not start.
- `Cannot find module '@al-ft/…'`, or a missing file under `dist`: Vitest or Node was
  run directly. Use `contrib test`.
- `[blueprint-stamp]`: unset `MIDGARD_REAL_BLUEPRINT_PATH`, or run
  `pnpm --dir demo run deployment:build preprod-testing`.
- Rows vanish, or `created by a different node schema`: two runs share a database. Do
  not set `MIDGARD_TEST_DATABASE_PREFIX` to a fixed value.
- A mock outside `tests/` has no effect: set `MIDGARD_TEST_WORKSPACE_BUNDLE=0`.

## Mutation checks

```sh
node scripts/contrib.mjs mutate --target demo/midgard-core/src/da-request-deadline.ts \
  --from '}, timeoutMs);' --to '}, timeoutMs * 1000);' --expect 'deadline'
node scripts/contrib.mjs mutate restore
```

This breaks the code on purpose, runs the related tests and puts the file back.
`--from` must match exactly once. Repeat the pair to try several breaks in one
file. For a file that is not TypeScript or JavaScript, name the tests with
`--file`. Exit 0 means a test caught the break (with
`--expect`, a failure matching the expression), 1 means none did, and 3 means the
run cannot say. If the process is killed outright, run `mutate restore`. The
broken file is in the tree while the tests run, so use a worktree nobody else is
editing.

## Builds

```sh
node scripts/contrib.mjs build --package midgard-sdk
node scripts/contrib.mjs native --package @al-ft/midgard-mpf-native
node scripts/contrib.mjs boundary --package midgard-core
```

`build` rebuilds a dist and the dists it depends on when they are stale: a file
that its build read, its own sources or configuration, or the installed packages
changed. `--force` rebuilds regardless. `test` already does this. `boundary` installs the
built package on its own and loads every export, which catches a missing
production dependency or an unexported file. It does not prove that a service
starts.

## Generated files

```sh
node scripts/contrib.mjs artifacts list
node scripts/contrib.mjs artifacts check --channel da-commitment-v1
node scripts/contrib.mjs artifacts sync --channel da-commitment-v1
```

`check` regenerates a channel and compares; `sync` writes the regenerated files
into the checkout, over any edited copy. The `regenerating-goldens-and-ledgers` skill says which
channels a change reaches.

## Worktrees

```sh
node scripts/contrib.mjs worktree create --branch lane/name --base origin/tx-validation
node scripts/contrib.mjs worktree setup
node scripts/contrib.mjs worktree remove /path/to/worktree
```

`create` puts the worktree beside the main checkout and runs `setup`, which
installs dependencies and copies a blueprint if another checkout has a matching
one. `remove` drops the worktree's
test databases with it, keeps the branch, and refuses while there are
uncommitted changes or commits no other branch holds; `--force` overrides.

## Results and leases

Two runs that write the same outputs take turns. A run that waits prints who it
is waiting for, and takes over by itself once that process is gone. `resources
list` shows the holders. If a wait never ends, find the process named in the
message before using `resources reclaim --resource ID`; do not delete lease
directories by hand.

`receipts verify --input FILE` checks that a saved result and its logs are
unchanged, and `receipts render` prints one.

## Devnet campaigns

`devnet campaign run --input FILE [--plan]` runs an ordered list of devnet
stages at one commit and resumes at the first stage that did not pass. The
example is `demo/midgard-node-tools/config/devnet-campaign.example.json`. For a
single devnet, use the `running-the-devnet` skill instead.
