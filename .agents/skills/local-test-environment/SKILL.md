---
name: local-test-environment
description: Get a Midgard checkout ready to run its tests and fix a broken test setup. Use in a fresh checkout or worktree, when Vitest reports "No test files found" or ECONNREFUSED on port 5433, when a blueprint or a dist file is missing or stale, or when `node scripts/doctor.mjs` fails.
---

# Local test environment

Run the test. `contrib test` prepares what the package needs first: Postgres, the
blueprint, the builds of the packages it depends on, and native programs.

```sh
node scripts/contrib.mjs test --package <name> --file tests/<file>.test.ts
node scripts/contrib.mjs test --package <name> --changed origin/tx-validation
```

In a new worktree, run `node scripts/contrib.mjs worktree setup` once first. When
something is still wrong, `node scripts/doctor.mjs` checks the machine, changes nothing
and prints a fix under each problem.

## When it fails

| What you see                                                    | What to do                                                                                                                                          |
| --------------------------------------------------------------- | --------------------------------------------------------------------------------------------------------------------------------------------------- |
| `ECONNREFUSED 127.0.0.1:5433`, or `No test files found`         | `bash scripts/start-test-postgres.sh start`. It uses a server that is already running                                                               |
| `[blueprint-stamp]`                                             | The blueprint is stale and could not be rebuilt. Unset `MIDGARD_REAL_BLUEPRINT_PATH`, or run `pnpm --dir demo run deployment:build preprod-testing` |
| `Cannot find module '@al-ft/…'`, or a missing file under `dist` | You ran Vitest or Node directly. Use `contrib test`, or `node scripts/contrib.mjs build --package <name>`                                           |
| Rows vanish, or `created by a different node schema`            | Two runs share a database. Unset `MIDGARD_TEST_DATABASE_PREFIX` and use `contrib test`                                                              |
| `no test file relates to the changes`                           | No test imports what you changed. If tests read that file another way, such as a fixture or a script they start, name the test file                 |
| One file was asked for and every file ran                       | A raw Vitest flag such as `--disable-console-intercept` took the file name as its value. Put files before flags                                     |
| The machine runs out of memory                                  | Fewer workers (`--maxWorkers 2`) and one suite at a time                                                                                            |

A mock of code outside `tests/` that has no effect can be caused by the bundle that
speeds up single runs. `MIDGARD_TEST_WORKSPACE_BUNDLE=0` turns it off.

## Shared between checkouts

All checkouts on a machine use the same Postgres, Docker and ports.

- Do not stop a Postgres you did not start.
- In a linked worktree, start the operator's Docker stack with
  `demo/mg-sequencer/scripts/operator-compose.sh`, never with plain `docker compose`,
  which would replace the main checkout's stack.
- Do not export a fixed `MIDGARD_TEST_DATABASE_PREFIX`. Two checkouts would delete each
  other's databases.

A local devnet is separate: see [running-the-devnet](../running-the-devnet/SKILL.md).
