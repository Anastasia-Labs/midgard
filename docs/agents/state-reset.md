# State Reset and Redeploy Rules

These rules cover every Midgard environment connected to real or persistent
Cardano network state.

A sequencer's or `mg-node`'s local stores are a rebuildable copy: the node
takes the confirmed ledger from a peer, checked against the UTxO root on L1,
and replays the blocks above it from retained DA. Wiping all of one node's
stores and rejoining is the supported repair for a corrupted store or a node
down past the DA retention window. Before wiping anything, read the
[operator procedure](../../docs-site/content/docs/operators/node/compatibility-rules.mdx):
it lists the stores, the steps and what the wipe loses. [review]

That repair stops short of:

- Part of a node's stores: one Postgres volume, the MPF directory alone, part
  of a run directory, or `docker compose down -v` on a volume other processes
  share. All of one node's stores go together or none do. [review]
- A DA committee member's database or blob directory inside the retention
  window; it answers availability challenges from them. [review]
- A watcher's journals. Its repair moves `watcher-journals.sqlite` aside and
  never deletes it; read the
  [watcher README](../../demo/mg-challenger/README.md) before repairing one,
  and never repair one with a proof in progress. [review]
- A provider, wallet, worker or readiness failure. A wipe repairs a lost,
  corrupted or expired store on the deployment operator's decision; it is
  not a debugging step. [review]

With no other node of the deployment up to serve the ledger, the only route is
a fresh on-chain deployment: contracts, reference scripts, scheduler, state
queue, hub oracle and operator lists from a clean deployment flow, then every
process on empty stores. [review]

For an authorized fresh deployment, discard the replaced deployment's local
state. Do not create database dumps, state archives, or copies of its deployment
files unless the user explicitly requests a backup. Preserve active credentials,
shared Cardano/Kupo provider data, unrelated databases, and evidence from the
current run. [review]
