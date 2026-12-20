# Evidence and ownership

Each execution writes owner-only logs and a receipt beneath the temporary
resource registry printed by the command. The terminal summary omits the
thousands of per-file digest entries; `--output FILE` saves the complete result.
Receipts carry argv, cwd, times, duration, exit/signal, input identities, log
hashes, actual assertion counts, filters, seed and database family. Preflight
attaches its step receipt paths to its existing check ledger.
Elapsed duration uses a monotonic clock. UTC observations are retained exactly;
`wallClockAdjusted` records backward clock corrections. Invalid timestamps or
missing/negative durations fail receipt creation and verification.

```sh
node scripts/contrib.mjs receipts verify --input /absolute/run/receipt.json
node scripts/contrib.mjs receipts render --input /absolute/run/receipt.json
node scripts/contrib.mjs resources list
node scripts/contrib.mjs resources reclaim --resource 'workspace:/absolute/checkout'
node scripts/contrib.mjs workspace inspect
```

Receipt validation refuses incomplete results, changed inputs, changed logs or
reports, inconsistent counts and version/help probes reclassified as builds.
Preserve the entire run directory when retaining evidence: a receipt whose log
has disappeared cannot prove execution. [script: scripts/contrib/receipts.mjs]

Resource observation lists process start, boot and PID namespace identities.
Launches are recorded before spawning; surviving managed child groups keep an
owner's lease occupied even after its parent dies. A run that waits on a lease
takes it over once its owner is abandoned: fully recorded, gone, and with no
surviving managed groups. It says so on stderr. `resources reclaim` applies
the same test by hand; neither sends a signal, drops a database or deletes a
deployment. Another PID namespace, a record without a namespace or
process-group tracking, or an unfinished launch remains unknown: it is waited
for and cannot be reclaimed. Child output and
elapsed time are bounded; cancellation joins the invocation's process groups
before releasing its lease. Killed orphan processes can remain zombies until
the host reaps them.

Cancel through the owning invocation and await its exit before starting a
replacement. A killed invocation leaves its lease, and the leases of the
runs it had started, for the next run to take over. A waiter that gives up
names the owner's pid and state: `owned` is a live run or its surviving
descendants, and `unknown` requires investigation. Never clear lease
directories to unblock a run.
Focused children default to 30 minutes and 16 MiB of output. Aggregate preflight
steps allow two hours and 128 MiB because full emulator suites run sequentially;
both paths still terminate and join their owned groups at the limit.
