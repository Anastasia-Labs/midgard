# Measuring committee throughput

Count a transaction once, at the first verified quorum for its block.
Deduplicate by transaction id across retries, forks and operator handovers.
Measure from the first selected batch through the last quorum, including
drain time. Record offers, refusals, outstanding work and completions.
A missing quorum, a steadily growing queue or an unfinished drain fails a
capacity run.

## Local regression check

From the repository root, with the normal disposable PostgreSQL service, run

```bash
MIDGARD_DA_LOAD_BLOCKS=10 MIDGARD_DA_LOAD_SERIAL=1 \
  node scripts/contrib.mjs test --package da-committee-node \
  --file tests/committee-load.test.ts --maxWorkers 1 --disableConsoleIntercept
```

This runs the current commit sequence. Each round sends the selected
prefix, then the trace as it becomes available after native execution,
then waits for the seal. Generation stands in for execution and runs
before the clock starts. The test drives the real sequencer message ports
and offer queue, with both ends on the producer's event loop.

To exercise overlapping blocks and catch-up under load, run

```bash
MIDGARD_DA_LOAD_BLOCKS=48 MIDGARD_DA_LOAD_TPS=6600 \
  MIDGARD_DA_LOAD_FAILURES=2 MIDGARD_DA_LOAD_RECOVER_AT=8 \
  MIDGARD_DA_LOAD_READ_EVERY=3 \
  node scripts/contrib.mjs test --package da-committee-node \
  --file tests/committee-load.test.ts --maxWorkers 1 --disableConsoleIntercept
```

- Without serial mode the driver interleaves selected and paired trace
  batches of up to 512 transactions. It schedules the next batch against
  the original clock, independently of seal completion. The default target
  is 10,000 tx/s. This tests the backend with incremental execution inputs.
- `MIDGARD_DA_LOAD_FAILURES=2` stops two connected first hops after warm-up.
  Their seats stay in the roster. `MIDGARD_DA_LOAD_RECOVER_AT` restarts them
  after that many measured seals are submitted. Each must download missing
  data from peers and hold the simulated landed commitments before live
  signing ends. Omit the restart to leave both offline.
- `MIDGARD_DA_LOAD_READ_EVERY` retrieves every Nth block from a signer.
  The final block is always read back. The reader verifies the commitment
  over the ordered blobs, decodes them and checks the transaction count.
- `MIDGARD_DA_LOAD_LARGE=1` changes the script redeemer from 32 to 1,152
  bytes. Each block contains 10,000 distinct signed transactions, with
  60% key transfers, 20% multi-asset transfers and 20% script spends.
- Setting `MIDGARD_DA_LOAD_BLOCKS` enables the local regression threshold
  of more than 5,000 tx/s and checks sampled blob pressure. The default
  checks one measured block after one warm-up block without a speed gate.

The driver prepares blocks on disk and checks transaction ids for
uniqueness in SQLite, including warm-up. Loading the measured blocks is
timed and reported as `inputMs`. Each of seven member threads uses four compiled check workers, a
native trie builder, its own database and a file store. Members check the
six DA roots and the producer verifies five signatures. The SDK validates
V1 header commitments, including the empty validation-trace root and count.
The packing test compares all six trie inputs and the decoded SDK view for
grouped and paired traces.

The JSON record includes time to quorum, seal latency, outstanding seals
and blobs, recovery rounds and read counts. Blob pressure is sampled
every 50 ms. Each submission records the number of transactions already
at quorum. Inspect the per-block
`lateMs` alongside outstanding seals. A sender falling further behind
schedule can leave the committee's queues empty even as input piles up.
`uploadRatio` divides successful producer blob-response bytes through
quorum by committed bytes. It includes discarded offers and repeats.
Measure interface traffic separately for partial writes, protocol framing,
manifests and encryption overhead.

This is a DA-only run. The UTxO roots and L1 clock, governance and queue
reads are fixtures. Producer manifests are in memory. There is no ledger
execution or L1 submission. All participants share the host, filesystem,
loopback network and disposable PostgreSQL service. These checks cannot
establish a production rate or validate operator handover.

## Distributed acceptance

Use the same build and profile on seven independent members with a
five-signature threshold. Run four operator instances with real handovers.
Measure the distribution of round-trip times and jitter on the links
across sites. Exercise 50–150 ms RTT. Use production durability including
PostgreSQL WAL and file sync. Keep generators, TLS readers and measurement
off the signing hosts. Record clock offsets, operator and block ids, profile
digest, build revision and resource limits.

1. Seed the actual retained history, including full blob files, manifests,
   queue rows and indexes. Cover the 15-day horizon and enough expired
   history to prune concurrently. Verify a new node can bootstrap. Keep
   live queue entries and any longer existing retention promises.
   At 5,000 tx/s, 15 days at 150,000 tx per full header requires 43,200
   headers. At 97 blobs per header that is 4,190,400 references. Use the
   actual measured file sizes and counts for the trial mix.
2. Warm up separately. For a two-hour observation at 6,000 tx/s require
   at least 43,200,000 distinct transactions to reach quorum **inside**
   the window. Offer slightly above the target to cover normal variation.
   Also require at least 6,000 tx/s through final drain. Check per-minute
   rates, input lateness and backlog across phase boundaries.
3. Rotate all four operators. Disconnect two members together, continue
   signing with five, then restore both. Measure catch-up to zero missing
   eligible headers while new blocks continue to sign. Exclude historical
   downloads from live throughput. Exercise rate-limited TLS reads and
   pruning throughout. Verify that no live or promised file expires,
   that the oldest eligible backlog shrinks under load, and that recovery
   still succeeds after restart. Record the queue and latency series.
4. Test 10,000 mixed tx/s separately. Look for one new independently
   attested 10,000-transaction block per second with bounded backlog.
   Repeat with larger redeemers. Report the highest sustained rate, queue
   growth and the limiting resource even if the target is missed.

For initial sizing use 1 Gbps full duplex per member and operator. At
625 compressed bytes per transaction, each full copy of 15 days of payloads
needs 4.05 TB at 5,000 tx/s, 4.86 TB at 6,000 tx/s or 8.10 TB at 10,000 tx/s.
Budget separately for WAL, indexes, pending data, delayed expiry and free
space. One payload copy needs 25, 30 or 50 Mbps respectively. Producer upload
at two copies is 50, 60 or 100 Mbps before relay, recovery and reader traffic.
Record actual bytes and disk latency to size the next run.
