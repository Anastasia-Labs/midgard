---
name: running-the-devnet
description: Start, relaunch, reset and wait on a local Midgard devnet, decide whether a change needs a new deployment, and read a service crash. Use when starting or restarting a devnet, node or DA committee; on a readiness timeout or restart loop; when a service exited; or when a service is ready but makes no progress.
---

# Running the devnet

`devnet-stack` runs a whole deployment on its own private chain: it generates
and funds the chain, deploys, and keeps the sequencer, node, DA committee and
watcher running. Everything lives in one absolute run directory. For live
Preprod runs use [midgard-e2e-acceptance](../midgard-e2e-acceptance/SKILL.md).

## Prove the whole lifecycle

From the repository root, with Node 24 (`demo/.nvmrc`):

```bash
run=/absolute/path/that/does/not/exist
make devnet-up RUN_DIR="$run" FURTHER_NODES=1
make devnet-join-node RUN_DIR="$run" NODE=2
make devnet-fault-journey RUN_DIR="$run" FAMILIES=invalidSignature
make devnet-down RUN_DIR="$run"
```

The fault journey commits a faulty block as one operator, checks that the
watcher proves the fault and removes the block, that the other operator
continues, and that the removed operator can rejoin. It exits non-zero at the
first step that fails. For deposits, transfers and withdrawals without a fault,
run `make devnet-journey`.

- `up` builds what is stale, resumes a partial run, and returns only once every
  service is ready and stays up. You need no separate wait command.
- `make devnet-status RUN_DIR="$run"` prints each service's readiness and its
  reasons. Logs are in `<run>/stack/logs/<service>.log`, and a further node's in
  `<run>/stack/node-<n>/`.
- `down` keeps all state. To discard a run, `down` it and delete the whole run
  directory, never a part of it.
- Allow about 13 GB of free memory. Keep the run directory's path short and off
  `/tmp`: a socket path has a length limit, and the watcher refuses `/tmp`.

Every verb and option is in the
[tools README](../../../demo/midgard-node-tools/README.md) under "Devnet stack".
The bare private chain, the watcher journeys and the Docker stack are in
[references/stacks.md](references/stacks.md).

## Ports and other people's runs

`generate.sh` prints the ports it chose. In the main checkout they start at
Ogmios 2337, Kupo 2442 and Postgres 5544; a linked worktree shifts every port,
service ports included, by its own offset. Two runs in one checkout collide, so
give the second its own `MIDGARD_ISOLATED_CHAIN_OGMIOS_PORT`,
`MIDGARD_ISOLATED_CHAIN_KUPO_PORT` and `MIDGARD_ISOLATED_CHAIN_POSTGRES_PORT`.
Service ports follow the Ogmios port.

Do not stop, reset or probe a devnet you did not start: `docker compose ls`
shows its run in the project name `midgard_isolated_chain_...`.

## Relaunch or redeploy

A relaunch restarts processes on the same deployment. A redeploy makes a new
one; for `devnet-stack` that means a new run directory.

| What changed                                                                | Do                                                          |
| --------------------------------------------------------------------------- | ----------------------------------------------------------- |
| Service TypeScript                                                          | `up` again; it rebuilds and restarts                        |
| A database schema                                                           | New run, or drop the database, create it empty, relaunch    |
| A validator, or a profile in `config/deployments/`                          | `pnpm --dir demo deployment:build <profile>`, then redeploy |
| `MIDGARD_CONSENSUS_PROFILE` in `demo/midgard-core/src/consensus-profile.ts` | Redeploy; every existing manifest is refused                |

Nothing compares a running deployment's scripts with the blueprint on disk. After
a validator change, a relaunch looks healthy and still runs the old script.

Local devnets use the `local-devnet-testing` profile. A long run keeps reading
the checkout, so do not edit `demo/*/src` in it while a journey is running; use a
second worktree.

## Ready is not working

`/healthz` says the process answers. `/readyz` says its dependencies are up. A
service can pass both and do nothing. To see progress, read twice, a block or
more apart, and compare pending work with completed work: `/pipeline-status` on
the sequencer, `counts` on a DA member's `/readyz`, `/v1/status` on the watcher.
An empty queue is idle, not stuck.

What each `/readyz` reason means, the default URLs and the log locations are in
[references/endpoints-and-logs.md](references/endpoints-and-logs.md).

## Reading a crash

1. Look before you restart: save `status` and copy the log. A restart loop
   overwrites the small Docker logs within minutes.
2. Read the first fatal line, not the last. For the sequencer that is
   `Startup protocol check failed:` or `node_startup_failed stage=... reason=...`.
3. Exit 78 means the service refused its configuration or deployment, and the
   supervisor does not retry it. Fix the cause, then run
   `node demo/midgard-node-tools/dist/devnet-stack.js recover-service --run-dir "$run" --service <name> --refusal-id <id from status> --note "<what you fixed>"`.
4. `held` in `status` is an operator's node that stopped after its removal.
   Bring it back with
   `node demo/midgard-node-tools/dist/devnet-stack.js join-node --run-dir "$run" --node <n> --rejoin`.
5. "All predefined address pools have been fully subnetted" means Docker is out
   of networks: remove unused networks from runs that are yours.
6. After rebuilding the L1 transport, a watcher-journey run still holds its old
   copy in `work/midgard-l1-node-transport`; start a new run.

Wiping stores to clear an error is not debugging. Read
[state-reset](../../../docs/agents/state-reset.md) first.
