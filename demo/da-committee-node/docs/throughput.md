# Measuring committee throughput

The unit is a distinct transaction in a block whose header and availability
commitment have reached the configured signature threshold. Count that
transaction once across repeats, retries and operator handovers. Start the
clock at the first selected batch and stop it after the last verified quorum.
Record how many transactions were offered, rejected, still queued and
attested. A run with a missing quorum, unbounded queue growth or an unfinished
drain cannot establish capacity.

## Reproduce the local check

Run from the repository root with the normal disposable PostgreSQL test
environment. Each command creates seven independent committee databases and
blob directories. Use one Vitest worker. The committee itself starts seven
member threads, 28 check workers and seven native trie builders.

```bash
MIDGARD_DA_LOAD_BLOCKS=10 node scripts/contrib.mjs test \
  --package da-committee-node --file tests/committee-load.test.ts \
  --maxWorkers 1 --disableConsoleIntercept
```

- Set `MIDGARD_DA_LOAD_LARGE=1` for 1,152-byte redeemers. The default is 32.
- Set `MIDGARD_DA_LOAD_FAILURES=2` to disconnect two live first-hop members
  immediately after warm-up and run the same workload on the five remaining
  members. Their seats and keys stay in the seven-member roster.
- `MIDGARD_DA_LOAD_BLOCKS` is the measured block count. Setting it enables
  the local throughput assertion above 5,000 transactions per second.
  Without it, the integration test runs one measured block after warm-up
  and checks correctness independently of host speed.

The generator prepares distinct signed transactions before timing. Each
10,000-transaction block contains 60% transfers, 20% multi-asset transfers
and 20% script spends with independently generated redeemer bytes. The test
releases 500 transactions and their paired trace entries every 50 ms. It
does not wait for one quorum before starting the next block. One initial
block warms the connections and workers. Generation and warm-up time are
excluded. The test keeps the prepared blocks in memory, so use short runs
on a development host.

The client contacts real libp2p members on loopback. Each member checks the
blobs, rebuilds the six DA roots, stores the block and signs. The producer
verifies the witnesses and retrieves the final block from a signer by its
header hash. The reader checks the commitment and transaction count.
`tests/committee-load-packing.test.ts` separately compares the six trie inputs
and the SDK's reconstructed view for grouped and paired traces.

The JSON result reports throughput through the last quorum, seal latency,
peak outstanding seals, a time series of seals and blobs at block boundaries,
the final outstanding count and recovery rounds. The producer's
`uploadedBlobBytes` counter increments after completing each blob response,
including retransmissions and offers omitted from the final manifest.
Divide its measured delta by total committed payload bytes. It excludes
manifest traffic, framing, encryption overhead and incomplete writes.
For link sizing, measure interface traffic as well.

This is a DA-only measurement. The operator's UTxO roots are
synthetic. The SDK checks V1 header commitments before timing, including the
empty validation-trace root and count. The producer manifest map is in memory, and the L1 clock, pool and
committee reads are fixtures. It omits ledger execution and L1 submission.
All members share the host, filesystem and test PostgreSQL service.
Disposable database durability settings can differ from production.

## Production acceptance

Use seven separate hosts with production durability, initially 8 TB NVMe and
1 Gbps per member. Require five distinct verified signatures and record the
actual network delay distribution across links with 50–150 ms RTT and jitter.
Use four operators with real handovers. Measure at least two hours at 6,000
mixed transactions per second, then exercise 10,000 with one independently
attested block per second. At 6,000 the minimum two-hour count is 43,200,000
distinct transactions reaching quorum.

Run live readers through rate-limited TLS ingress. Lose two members, verify
continued signing, restore them and measure recovery to zero missing eligible
headers while live throughput holds. Populate the full 15-day retained
volume, exercise pruning concurrently and verify fresh-node bootstrap.
Preserve live queue entries and any longer promises of existing deployments.

Save the profile digest, code revision, machine and disk configuration, block
and operator identifiers, proof verification outcomes, distinct transaction
counts, and a time series of queue sizes, latency and traffic. Report each
phase independently. Include the drain in the rate and inspect queue trends
throughout the run. Separate historical catch-up from new live transactions.
