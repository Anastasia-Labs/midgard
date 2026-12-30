---
name: running-the-devnet
description: Start, relaunch and reset a local Midgard devnet, decide whether a change needs a new deployment, and read a service crash. Use when starting or restarting a devnet, node or DA committee; when a service exited or restarts in a loop; or when it is ready but makes no progress.
---

# Running the devnet

`devnet-stack` runs a whole deployment on its own private chain. From the repository
root:

```bash
run=/absolute/path/that/does/not/exist
make devnet-up RUN_DIR="$run" FURTHER_NODES=1
make devnet-join-node RUN_DIR="$run" NODE=2
make devnet-fault-journey RUN_DIR="$run" FAMILIES=invalidSignature
make devnet-status RUN_DIR="$run"
make devnet-down RUN_DIR="$run"
```

The fault journey commits a faulty block, checks that the watcher proves the fault and
removes it, that another operator continues, and that the removed one can rejoin.
`make devnet-journey` runs deposits, transfers and withdrawals without a fault.

- `up` builds what is stale, resumes a partial run, and returns only when every service
  is ready. No separate wait is needed.
- `up` rewrites the tracked `demo/midgard-core/src/generated-deployment-profiles.ts`. Do
  not commit that; `git restore` it when the run is finished.
- A fault journey that exits 0 without printing `rejoining node` removed no operator.
- `make devnet-down` keeps all state and leaves the chain's containers running. To stop
  those too, run `node demo/midgard-node-tools/dist/devnet-stack.js down --run-dir "$run" --l1`.
  To discard a run, do that and delete the whole directory, never part of it.
- It needs about 13 GB of free memory. Keep the run directory's path short and outside
  `/tmp`.
- A second run in the same checkout needs its own
  `MIDGARD_ISOLATED_CHAIN_OGMIOS_PORT`, `_KUPO_PORT` and `_POSTGRES_PORT`.
- Do not stop or reset a devnet you did not start. `docker compose ls` shows whose it is.
- Do not edit `demo/*/src` in the checkout a run is using.

Other verbs are in the [tools README](../../../demo/midgard-node-tools/README.md). For
only the chain, see its
[isolated-chain README](../../../demo/midgard-node-tools/devnet/isolated-chain/README.md).

## Relaunch or redeploy

| What changed                                                                | Do                                                                      |
| --------------------------------------------------------------------------- | ----------------------------------------------------------------------- |
| Service TypeScript                                                          | `up` again                                                              |
| A database schema                                                           | A new run                                                               |
| A validator, or a profile in `config/deployments/`                          | `pnpm --dir demo deployment:build local-devnet-testing`, then a new run |
| `MIDGARD_CONSENSUS_PROFILE` in `demo/midgard-core/src/consensus-profile.ts` | A new run                                                               |

Nothing compares a running deployment's scripts with the blueprint on disk. After a
validator change, a relaunch looks healthy and still runs the old script.

## When something is wrong

- **Ready is not working.** `/readyz` only says dependencies are up. Read progress twice,
  a block or more apart: `/pipeline-status` on the sequencer, `counts` in a DA member's
  `/readyz`, `/v1/status` on the watcher. An empty queue is idle, not stuck.
- **A `/readyz` reason:** search for that one code in
  [readiness-and-logs.md](../../../docs/operations/readiness-and-logs.md), which also
  lists ports and log locations.
- **A crash:** copy the log before you restart, and read the first fatal line, not the
  last.
- **Exit 78** means the service refused its configuration, and nothing retries it. Fix the
  cause, then run `node demo/midgard-node-tools/dist/devnet-stack.js recover-service
--run-dir "$run" --service <name> --refusal-id <id from status> --note "<fix>"`.
- **`held` in `status`** is an operator's node that stopped after its removal. Bring it
  back with `devnet-stack.js join-node --run-dir "$run" --node <n> --rejoin`.
- **"All predefined address pools have been fully subnetted"**: remove unused Docker
  networks from your own runs.

Wiping stores to clear an error is not debugging. Read
[state-reset](../../../docs/agents/state-reset.md) first.
