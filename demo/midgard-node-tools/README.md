# Midgard Node Tools

End-to-end, stress, and acceptance tooling that drives a Midgard node from the
outside. It is a separate package with its own binary on purpose: none of these
commands ship in the operator's `mg-sequencer/dist/index.js`. Runtime benchmark
options still require their explicit configuration gates.

## What This Package Holds

- `src/index.ts`: the `midgard-node-tools` CLI (`dist/index.js`).
- `src/commands/`: the e2e finalizer, managed-service commands, stress wallets,
  the corpus generator/verifier, and the bounded L2 stress harness.
- `src/e2e/`: the process supervisor, structured step runner, run summary
  and DA gates.
- `devnet/isolated-chain/`: the private local chain the watcher journeys and
  `devnet-stack` run on (see its [README](devnet/isolated-chain/README.md)).
- `tests/`: the suites for all of the above.

## How It Relates To `mg-sequencer`

The tooling compiles the operator package from source. `mg-sequencer`'s
`exports` map carries only the `midgard-source` condition
(`mg-sequencer/<subpath>` for `src/`, `mg-sequencer/tests/<subpath>` for test
helpers); tsc, typescript-eslint, and vitest resolve it directly, and `tsup`
inlines every `mg-sequencer` module this bundle imports. The operator package
never grows a per-module dist for anyone to resolve, and the operator CLI does not register these tooling commands.

Neither package has a `@/` alias: use relative specifiers inside a package and
`mg-sequencer/<subpath>` from here. ESLint enforces both.

## Build And Run

```sh
cd demo/midgard-node-tools
pnpm build
node dist/index.js --help
```

Runtime configuration is the node's: the CLI loads the same dotenv and
`NodeConfig` the operator binary does, so run it from (or point it at) the node
checkout whose `.env`, `logs/`, and `dist/index.js` a command should use.

## Persistent Preprod setup and wallet tests

Run `pnpm --dir demo/midgard-node-tools run e2e-stack --config /absolute/path/stack.json`
from the repository root. It saves confirmed progress, resumes the deployment,
starts the existing Compose stack and checks deposits, transfers and automatic
withdrawal payments (supporting both `committee-v1` and Celestia Mocha
`celestia-v1` via `config/preprod-celestia-mocha-stack.example.json`). See
[configuration and recovery](docs/PREPROD_STACK.md).
This is the only live acceptance flow; the operating runbook is
`.agents/skills/midgard-e2e-acceptance` at the repository root.

## Commands

| Command                                          | Purpose                                                                                              |
| ------------------------------------------------ | ---------------------------------------------------------------------------------------------------- |
| `e2e-stack`                                      | One-command persistent Preprod setup, resume and wallet journeys                                     |
| `e2e-start-service`                              | Managed service start                                                                                |
| `e2e-finalize-summary`                           | Re-derives an `e2e-stack` run's functional summary (`summary.json` + `summary.md`)                   |
| `e2e-stress-l2-throughput`                       | Opt-in bounded L2 transfer stress with SQL-grounded stage metrics                                    |
| `create-l2-wallet`, `stress-wallets:*`           | Persisted stress wallets: create, prepare, fan-out, consolidate, drain                               |
| `stress-corpus-generate`, `stress-corpus-verify` | Signed NDJSON transaction corpus for repeatable benchmarks                                           |
| `celestia-devnet`                                | Start, inspect, or stop a local Celestia DA instance (`mock` or `celestia-appd` + `celestia` bridge) |
| `sign-deployment-release`                        | Sign a finalized deployment into a new release directory that public `listen` and the watcher verify |

`e2e-stack` records every command it runs through the structured step runner
in its run directory's `attempts/`. `e2e-start-service` supervises
hand-started devnet processes (see `.agents/skills/running-the-devnet`).
`e2e-finalize-summary --stack-config <path>` re-derives an `e2e-stack` run's
functional evidence from its journal, receipts, node and database. Live
52-family fault-proof journeys run via `pnpm run watcher-journeys:all`; see
`.agents/skills/midgard-e2e-acceptance/references/release-readiness.md`.

## Parallel Fanout Stress Wallets

Parallel fanout stress uses independent L2 wallets so concurrent workers do not
race on the same wallet UTxO. Generate a larger pool once, source the generated
env file, then prepare the subset needed for a run. Run from the node checkout
so the wallet directory and `.env` resolve there:

```sh
cd demo/mg-sequencer
TOOLS_CLI=../midgard-node-tools/dist/index.js

node "$TOOLS_CLI" create-l2-wallet \
  --count 128 \
  --out-dir .stress-wallets

. .stress-wallets/stress-wallets.env

node "$TOOLS_CLI" stress-wallets:prepare \
  --count 64 \
  --lovelace-per-wallet 12000000 \
  --verify-timeout-ms 1200000 \
  --out-dir .stress-wallets \
  --funding-wallet-seed-phrase-file "$FUNDING_SEED_FILE"
```

`stress-wallets:prepare` pays the deposits from a dedicated L1 wallet, named by
`--funding-wallet-seed-phrase-file` (a mode-0600 file) or
`--funding-wallet-seed-phrase-env`; it refuses the node's own wallets. It
reads existing wallet JSON files, creates missing files
only when `--create-missing` is passed, submits one deposit for each wallet that
does not already have sufficient spendable L2 funding, and waits until the
running node's `/utxos?address=...` endpoint shows each wallet funded. The node
ingests and projects the deposits itself; they become spendable once a
confirmed header includes them. A deposit is due five minutes after its
validity upper bound on the testing profiles, so the example allows 20 minutes
instead of the five-minute default. The
wallet directory contains private seed phrases and is gitignored.

After preparation, pass the generated argument file to the stress runner. Use 16
as the first serious concurrency target, then 32 and 64:

```sh
STRESS_WALLET_ARGS="$(tr '\n' ' ' < .stress-wallets/stress-wallets.args)"

node "$TOOLS_CLI" e2e-stress-l2-throughput \
  --mode parallel-fanout \
  --count 256 \
  --concurrency 16 \
  $STRESS_WALLET_ARGS

node "$TOOLS_CLI" e2e-stress-l2-throughput \
  --mode parallel-fanout \
  --count 512 \
  --concurrency 32 \
  --unsafe-allow-large-stress \
  $STRESS_WALLET_ARGS

node "$TOOLS_CLI" e2e-stress-l2-throughput \
  --mode parallel-fanout \
  --count 1024 \
  --concurrency 64 \
  --unsafe-allow-large-stress \
  $STRESS_WALLET_ARGS
```

By default (and for `--route node` / `--route public-ingress`), the runner submits
to the endpoint at `--endpoint` (default `MIDGARD_NODE_URL`, typically the sequencer)
and reads `/utxos` and `/tx-status` from the `mg-node` at `--read-endpoint` (default
`MIDGARD_READ_URL`, then `--endpoint`); the sequencer serves neither. With
`--route mg-node`, pass an explicit `mg-node` `--endpoint` (or `--read-endpoint` /
`MIDGARD_READ_URL`, for example `http://127.0.0.1:3001`) so submissions exercise the
production `mg-node` -> sequencer forwarding path over the `127.1.x.1` loopback spread.
The `stress-wallets:*` commands take one `--endpoint`, which is then an `mg-node`:
it serves the reads and forwards `/submit`.

The corpus generator and verifier are documented next to the throughput
benchmark scripts they feed, in
[`../mg-sequencer/README.md`](../mg-sequencer/README.md#valid-throughput-stress-test).

## Testing

```sh
cd demo/midgard-node-tools
pnpm run typecheck
pnpm test
```

The vitest suite reuses `mg-sequencer`'s per-worker Postgres shard scheme under
its own database prefix (`midgard_tools_test_w<N>`), so it never shares a
database with a concurrently running node suite. `pnpm test` also runs the
isolated-chain asset tests (`test:isolated-chain:assets`).

`pnpm run journey-replay:warm-up` fills a stack fault drill's replay store
before the drill. It runs from source through
`devnet/watcher-journeys/run-journey-source.mjs`, because the replay code it
shares with the drill imports the watcher's test support, which exists only as
source and is not in any build.

The stack fault drill funds its ledger owner itself, before any family's
timer starts.

## Devnet stack

`dist/devnet-stack.js` (`pnpm run devnet <verb>`) runs a whole Midgard
deployment, node, DA committee and watcher, on a private isolated chain in one
absolute run directory. Every verb takes `--run-dir`.

| Verb                 | Purpose                                                                                           |
| -------------------- | ------------------------------------------------------------------------------------------------- |
| `up`                 | Build what is stale, generate, fund, deploy and start everything; resumes a partial run           |
| `supervise`          | Run and keep alive every service of a deployed run (`up` starts it)                               |
| `status`             | Print the supervisor, each service's liveness and readiness, DA status and every endurance reason |
| `journey`            | Run the user journey (deposits, L2 transfers, withdrawals to L1 payout); resumes from its journal |
| `drill`              | Inject faults one at a time and check each recovers with no manual step                           |
| `acceptance`         | Run the fresh full journey and the run's finite drills                                            |
| `acceptance-payouts` | Read and verify four exact canonical payouts at one fresh native boundary, within explicit bounds |
| `join-node`          | Start an operator's node and register its operator (see below)                                    |
| `recover-service`    | Request one validation attempt for a refused service (see below)                                  |
| `down`               | Stop the services; the chain, deployment and all state are kept                                   |

## Devnet wallet fee runway

A default `devnet-stack` run funds twelve roles once from the generated
chain's genesis UTxO. There is no role-wallet refill loop. The private chain
has 4 billion ADA total supply, with 1 billion delegated and 3 billion in the
bootstrap UTxO. This is an isolated-chain funding difference, not a change to
Preprod protocol parameters.

The policy in `devnet/preprod/funding-policy.json` targets **180 days with a
5× margin**. Seven submitting service wallets reserve 20 ADA per transaction
at 4,320 transactions/day (one per mean 20-second Cardano block). These are
**planning estimates**, not measured role burn or enforced admission limits.
Each reserves 77,760,000 ADA for fees, representing 900 days at that planning
rate or 180 days at five times the rate. Startup protocol capital is additional.
Each wallet also receives a separate 50 ADA pure-ADA collateral output, above
150% of the 20 ADA planning fee. Users retain five independent spending outputs.

| Role                             | Planned tx/day | Main funding, ADA |
| -------------------------------- | -------------: | ----------------: |
| operator                         |          4,320 |        77,960,000 |
| merge                            |          4,320 |        77,810,000 |
| settlement                       |          4,320 |        77,810,000 |
| daAvailability0, daAvailability1 |     4,320 each |   77,780,000 each |
| watcherProver                    |          4,320 |        77,810,000 |
| watcherAvailability              |          4,320 |        77,780,000 |
| referenceScript                  |   startup only |           100,000 |
| daCosigner                       |   startup only |             1,000 |
| userA, userB, userC              |        24 each |      482,000 each |

Total bootstrap role funding including collateral is **546,277,600 ADA**,
leaving 2,453,722,400 ADA before bootstrap fees, existing reserve-float costs
and any further nodes.
Reference-script startup capital covers 1,000 publications at the 20 ADA
planning fee with the same 5× margin. Users reserve 432,000 ADA for fees at
24 transactions/day plus their original 50,000 ADA journey holdings; transfers
and deposits consume holdings separately from fees.

The 20 ADA planning fee is an allowance well above the largest observed
signed transaction's size and execution charges; it is not a protocol maximum.
No steady-state role fee series has been measured. Re-measure actual daily
burn after the final fresh run; usage exceeding the planning envelope or
protocol-cost changes shorten this conditional runway.

The stack funds its role wallets once; it schedules no online treasury
transfers to them.

## Devnet Celestia DA backend

Pass `--da-backend celestia` on a run's first `devnet-stack up` to deploy and run
against Celestia (`celestia-v1`) instead of the local DA committee:

```sh
node dist/devnet-stack.js up --run-dir /absolute/run --da-backend celestia \
  [--celestia-mode mock|local-node] [--celestia-namespace midgard] [--celestia-bin-dir /path/to/bin]
```

The backend choice (`committee-v1` or `celestia-v1`), mode, and namespace are
persisted in `stack/da-backend.json` and fixed for the run. Under `celestia-v1`,
`up` skips committee databases, libp2p DA manifests, committee/public-retained-DA
processes, and DA bond pool backing, starts local Celestia (`midgard-celestia-mock`
or `celestia-appd` + `celestia bridge`) under `stack/celestia`, wires
`CELESTIA_RPC_URL` and the `0600` `CELESTIA_AUTH_TOKEN_FILE` into `node` and
`watcher`, reports Celestia status under `status`, and stops local Celestia on
`down`.

## Devnet DA committee

The default committee has two members and requires both signatures.
Set `--committee-size 7` on the first `up` to require five of seven signatures.
Each member has its own signing key, libp2p identity, database, blob store and
availability wallet. The five additional availability wallets cost 77,780,050 ADA
each including collateral. The cosigner funds the initial bond pool top-up.
Committee size and operator count are fixed for the run. This remains a private
chain with the local testing profile.

To start four operators with the seven-member committee, choose a fresh run
directory and run these commands from `demo/midgard-node-tools`.

```sh
run=/absolute/new-run
node dist/devnet-stack.js up --run-dir "$run" --further-nodes 3 --committee-size 7
for n in 2 3 4; do
  node dist/devnet-stack.js join-node --run-dir "$run" --node "$n"
done
node dist/devnet-stack.js status --run-dir "$run"
```

The replica routes submissions using each operator's payment key hash.
`status` reports committee size and threshold alongside the DA bond and
service readiness. Use `node dist/devnet-stack.js down --run-dir "$run"` to
stop the run.

## Devnet further nodes

A `devnet-stack` run has one node, the stack's own (node 1). `up
--further-nodes N` adds N further operators' nodes to the run, numbered from 2,
on both `committee-v1` and `celestia-v1` runs. The number is fixed on the run's
first `up` and cannot change afterwards: the funding transaction pays each
further node's operator, merge, reference-script and settlement wallets at the
budgets above (233,680,200 ADA per node), and on `committee-v1` runs the DA
committee's manifests admit each further node's libp2p identity (on
`celestia-v1`, each node binds its DA-agnostic libp2p host via
`P2P_LISTEN_MULTIADDRS` and `P2P_PRIVATE_KEY_SOURCE`). Both are written once.

`up` starts none of them. Start one when the scenario calls for it:

```sh
node dist/devnet-stack.js join-node --run-dir /absolute/run --node 2
```

`join-node` creates the node's database, starts the node under its own
supervisor, waits until `/readyz` answers ready, and registers the node's
operator (`--no-register` skips that; with it, `--no-wait` returns once the
supervisor has started). A further node has its own wallets,
database (`<run database>_node_<k>`), ledger store and logs
(`stack/node-<k>`). Node `k` uses the stack node's HTTP port plus `k` and
metrics port plus `k - 1`. The replica uses the intervening HTTP port.
A further node holds no DA committee key. Its `LEDGER_SNAPSHOT_PEERS` are
the run's other nodes, so a node started after blocks have merged takes the
confirmed ledger from them, and every node lists the others in `L2_TX_PEERS`.

`--rejoin` is for a node that stopped because its operator was removed: such
a node exits as soon as it starts, so `join-node` registers the operator
again with the node stopped, through the run's Kupo and Ogmios, and only then
starts it. `--node 1` is the stack's own node, a service of the run's
supervisor: `join-node` starts it by releasing the supervisor's hold on it
(`stack/services/held/node.json`), which is also how the fault drill keeps
it stopped.

`status` lists each further node's supervisor and service under
`furtherNodes`, and `down` stops them before the stack. A further node's
supervisor counts as a user of the run, so an `up` that would rebuild the
run's code refuses while one runs.

## Devnet fault drill

The watcher journeys can attach to a running `devnet-stack` run and commit a
faulty block against its own services, as they do against a Preprod
`e2e-stack`. The run's `mg-node`, DA committee and watcher play their own
roles. One of its two operator nodes is the adversary: the drill holds that
node stopped, signs a faulty block with its operator key, and publishes the
payload as its DA producer. The other node is the honest one. The run's
watcher proves the fault and removes the block while the adversary is still
scheduled, so the removal transaction itself appoints the honest operator,
whose node commits the next block on the last honest one.

It needs a run created with one further node, whose operator is registered:

```sh
run=/absolute/run
node dist/devnet-stack.js up --run-dir "$run" --further-nodes 1
node dist/devnet-stack.js join-node --run-dir "$run" --node 2
```

Then, from this package, with the drill's environment:

```sh
export MIDGARD_WATCHER_JOURNEY_DEPLOYMENT=devnet-stack
export MIDGARD_WATCHER_JOURNEY_DEVNET_STACK_RUN_DIR="$run"
export MIDGARD_WATCHER_JOURNEY_STACK_RUN_ID=fault-1
pnpm run journey-replay:warm-up
MIDGARD_WATCHER_JOURNEY_CATEGORIES=invalidSignature \
  pnpm exec vitest run -c vitest.watcher-journeys.config.ts \
  devnet/watcher-journeys/journey.test.ts
```

A family the committee attests ends with the adversary's operator convicted
and its node stopped. Register it again before anything else uses the run:

```sh
node dist/devnet-stack.js join-node --run-dir "$run" --node <adversary> --rejoin
```

- The run id names the drill's directory,
  `<run>/stack/fault-journeys/<run id>`. Keep it to resume a drill.
- The adversary is the node whose operator can commit the fault soonest: the
  one the scheduler appoints when the drill opens, while at least 15 minutes
  of its shift remain, and otherwise the other, whose shift is next. Node 1
  is the stack's own node and node 2 the further one. The choice is recorded
  in the drill's `drill-roles.json` and a resumed drill keeps it.
  `MIDGARD_WATCHER_JOURNEY_DEVNET_STACK_ADVERSARY_NODE=1` or `2` fixes it
  instead.
- Every node runs until the drill stages its first fault, so the deposit that
  funds the drill's L2 outputs is published at once and whichever operator is
  scheduled commits it. That block ends at the deposit's inclusion time, five
  minutes after the deposit, and a header cannot end before the one it
  follows, so a run's first family commits its fault about six minutes after
  it starts. The drill waits for a shift's end only when too little of the
  current one remains.
- The fault commits anywhere in the adversary's shift that still holds a
  commit and the fault's header (218,000 ms on the `local-devnet-testing`
  profile). `STACK_LATE_SHIFT_LEAD_MS` is not read: a Preprod `e2e-stack`
  drill commits that long before the shift's end, so that the honest node's
  shift starts on the fault, but this run's watcher removes a fault sooner
  than the shortest lead.
- A family the committee attests fails unless L1 shows the removal inside the
  adversary's shift, the removal's own scheduler output appointing the honest
  operator, and the honest node's next block landed under that appointment
  before the adversary's shift would have ended. Its `result.json` records
  them as `successorStage: appointed-by-fault-removal`.
- The drill signs the fault's commit with the adversary node's operator
  wallet. Node 2's merge wallet key owns the L2 outputs the fault spends, and
  node 2's reference-script wallet, which no running process spends, pays the
  deposit that funds them.
- Reads of the honest node's ledger (`/utxos`, `/tx-status`) go to the run's
  `mg-node`; transfers and the readiness hold are the honest node's own.
- The last family starts the adversary's node again and waits until it
  reports its operator removed and exits. The run's supervisor leaves a node
  that exits that way stopped. `join-node --rejoin` registers the operator
  again with the node stopped, through the run's Kupo and Ogmios, and then
  starts the node; when node 1 was the adversary, the wallet journey and
  `status` need it.
- Known limit: a family's last stages need the run's watcher to report
  `ready`. After the watcher corrects a fault it keeps that fault's proof
  deadline open, so on `local-devnet-testing` its readiness turns
  `deadline_at_risk` 150 s after the fault's block time and stays not ready.
  The honest node's next block lands close to that moment. A family whose
  successor lands after it, and any further family on the same watcher
  process, stalls at "healthy processing after correction" with every earlier
  stage done.
- Stop the drill with its own process. The adversary's node is started again
  when the drill ends or dies; `join-node --node <adversary> --no-register
--no-wait` starts it by hand.

## Devnet service refusals

`node dist/devnet-stack.js status --run-dir /absolute/run` reports a service
that exited 78 as `ready: false`, with reason
`configuration_or_deployment_refused` and a `refusal` record containing its
current `refusalId` and log path. The refusal survives supervisor replacement.
Exit 70 and signal exits retain the normal bounded restart policy. Elapsed time
or changing a file never authorizes another attempt after exit 78.

Correct the cause shown in the role's log using that role's normal operational
procedure, then request one validation attempt:

```sh
node dist/devnet-stack.js recover-service --run-dir /absolute/run \
  --service watcher --refusal-id TOKEN_FROM_STATUS \
  --note "Operator explanation of the external correction"
```

The note records an operator's explanation; it is not verified configuration
or chain evidence. The command checks the existing run, completed deployment,
public contract-manifest pin, fresh code and running supervisor's service set.
The queued permission binds that exact runtime code and service set. The daemon
checks both when consuming it and again after asynchronous prestart work; stale
or incomplete permissions stay refused and need a new explicit request. Missing
recorded identities or deployment artifacts are refused without generating or
copying replacements. Restore exact recorded state or explicitly create a new
run through the deployment procedure.

The child retains all its normal integrity checks. The refusal clears only
when that attempt answers its configured readiness probe positively; a failed
attempt stays held, and another exit 78 creates a new token. Roles without a
validated readiness probe require an explicit service-specific recovery design.

The public retained-DA reader uses its own `/readyz` on the declared loopback
port `7406 + portOffset`; `/healthz` alone never clears a refusal. The reader
checks its bound libp2p listener and a live SELECT with its recorded read-only
database role. Restore connectivity and the exact recorded SELECT privileges;
do not substitute committee credentials or recreate retained tables. Request
`recover-service --service public-retained-da` with the token shown in status
and an explanation of that correction. The same code, deployment and service
set guards apply; switching the port or credentials requires the normal
controller/deployment procedure, not an old queued recovery request.

Known watcher refusals require correcting runtime configuration, restoring the
verified deployment authority/rule bundle for the same deployment, or matching
the release's finality policy. System errors such as an unavailable file retain
the watcher's transient classification. A correction that changes deployment
identity, genesis, protocol parameters or the public manifest requires the
normal explicitly authorized deployment procedure and a new run when required;
`recover-service` cannot adopt that change. Broken ancestry or missing retained
history needs authenticated recovery, not a configuration guess,
checkpoint reset or timer clearance.
