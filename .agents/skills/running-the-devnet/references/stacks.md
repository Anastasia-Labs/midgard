# The other local stacks

`devnet-stack` (in [SKILL.md](../SKILL.md)) is the default. Use these when you
need only a part of it.

## Private chain only

Cardano node, Ogmios, Kupo and Postgres with no Midgard services. The authority is
its [README](../../../../demo/midgard-node-tools/devnet/isolated-chain/README.md).
From `demo/midgard-node-tools`:

```bash
run=/absolute/fresh/run-dir                 # must not exist
MIDGARD_ISOLATED_CHAIN_RUN_DIR="$run" devnet/isolated-chain/scripts/generate.sh
devnet/isolated-chain/scripts/up.sh "$run"  # genesis starts two minutes after generation
devnet/isolated-chain/scripts/down.sh "$run"
```

A run is generated once and never regenerated in place. `up.sh` appends each
service's output to `<run>/logs/<service>.log`. Its wait accepts Kupo's 202
answer, so Kupo may still be catching up when it returns.

Local differences from the target network (identity, genesis start, funding,
topology) are allowed; protocol parameters, cost models and execution limits are
not. Match Preprod's.

## Watcher journeys

The same chain, with genesis paths the watcher can read, driven by a Vitest suite.
From `demo/midgard-node-tools`:

```bash
MIDGARD_WATCHER_JOURNEY_RUN_DIR=/absolute/fresh/run-dir \
  sh devnet/watcher-journeys/scripts/generate.sh
```

Start and stop its chain with `up.sh` and `down.sh` above. The suite, its
configuration and its records are described in
[automatic watcher journeys](../../../../docs/fault-proofs/automatic-watcher-journeys.md).

## Docker stack

`demo/mg-sequencer/docker-compose.yaml` runs the sequencer with Postgres and
monitoring; `docker-compose.kupmios.yaml` adds a Cardano node restored from a
Mithril snapshot of the network in `NETWORK`. It is not a private chain. The
bring-up order is in the
[sequencer README](../../../../demo/mg-sequencer/README.md), "With Docker".

- In a linked worktree use `demo/mg-sequencer/scripts/operator-compose.sh`
  instead of `docker compose`. Bare compose there takes over the main checkout's
  containers. `--print-env` lists the worktree's ports.
- In the main checkout its Postgres uses port 5433, as does the test Postgres,
  so only one of them can run.
- `midgard-node` restarts forever when it crashes. Check `docker compose ps` for
  a loop instead of waiting on it.
- Do not delete `cardano/db` or `cardano/kupo` for a Midgard reset; they are the
  L1 provider's data and take hours to rebuild.
