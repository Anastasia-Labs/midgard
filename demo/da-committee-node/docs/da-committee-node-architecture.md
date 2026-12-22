# Midgard DA committee node architecture

A committee member signs a commitment to a block whose bytes it has checked
and stored. The producer collects matching signatures and supplies the quorum
to the L1 transaction. A watcher retrieves the bytes independently and checks
the L2 execution against the authenticated header. These checks serve
different purposes. A committee signature alone cannot establish that the
state transition was valid or that a remote reader can fetch the data.

## Contract boundary

A signer has a zero-based seat in the deployed ordered committee. At startup
the member checks that its signing key and libp2p identity both match that
seat. The L1 follower reads the live DA parameters. The member only signs
when the committee hash and threshold agree with the deployment. A change
in those parameters can invalidate a certificate until a fresh quorum signs.

The commitment binds the deployment identity, header hash, byte length,
response geometry and tranche descriptors. The member signs
`daAvailabilityAttestationMessage(commitment)`. Each witness is the signer
index byte followed by the 64-byte Ed25519 signature. The producer collects
distinct matching witnesses in signer order. The pooled DA bond backs the
committee. A challenge that times out can slash the pool.

## Publish and attest

1. The producer cuts ordered block entries into content-addressed blobs. A
   blob carries at most 1 MiB and a manifest lists at most 256 blobs. The
   manifest binds the canonical header to the ordered blob IDs and byte
   lengths. The block bytes are the concatenation in manifest order.
2. The producer gossips offers and a manifest. A member reuses local blobs,
   requests missing ones from peers and announces the IDs it can supply.
   The member limits open blocks, unsigned blobs and requests in flight.
   [Transport constants](../../midgard-core/src/da-blob.constants.ts) define
   the bounds for the deployment-scoped TCP, Noise and Yamux protocols.
3. Four worker threads per member decode and check blobs. They return the six
   sets of trie leaves plus block counters. [Block checks](../src/da/block-check.ts)
   aggregate canonical transaction bytes and ledger operations, check the
   transition index bound and compare the six counted roots to the header.
   The pinned native trie builder computes the roots. The member checks
   normal transaction encodings and forced transaction bindings. Full L2
   execution and fault proofs belong to the independent watcher.
4. A worker computes the availability commitment over the ordered blob
   files. The member checks the DA parameters, takes the block write lock
   and confirms that PostgreSQL still holds its instance lock for this
   process before signing. An existing row with a different
   commitment prevents signing. A matching row returns its stored signature,
   if any. A header that can no longer land cannot acquire a new signature.
5. The member publishes the attestation after the durable hold succeeds.
   No periodic tick or L1 transaction submission stands between receipt of
   the last required blob and checking the block.

## Canonical block store

Each member needs its own PostgreSQL database and durable absolute blob path.
`committee_deployment` binds the database to the deployment.
`committee_blocks` stores the header, commitment, optional signature, block
slot and landing status. `committee_block_blobs` records ordered references
by header. Two blocks may share one blob file.

The [hold](../src/store/held-blocks.ts) writes files to the pending directory,
commits the block row and references together, then moves the files into
place. On startup the member recovers pending files needed by committed rows
and drops unreferenced pending data. The database and blob directory form a
single recovery unit. Keep both together when moving a member.

## Landing, recovery and retention

The member's own L1 follower reads Cardano blocks through the local node.
It projects state-queue outputs and rewinds them on rollbacks. Each tick
compares landing changes against held blocks. A newly landed header that is
missing locally enters a bounded list. Backfill works on up to 32 of the
oldest wanted headers whose queue outputs remain unspent. It requests the
manifest and missing blobs from peers and checks the bytes against the
authenticated commitment before holding the block without signing.

The tick discovers new work and retries unsuccessful requests every 15
seconds by default. A completed recovery frees a slot immediately. Live
blocks take priority over recovery work. When the wanted list reaches its
bound, the comparison pauses and readiness names the condition. The member
resumes as recovery makes room.

The follower's PostgreSQL prune step settles landing and expires blocks in
the same transaction as the queue history it uses. Once the final boundary
passes a block's last possible landing slot, a block that never landed can
be removed. For a landed block, the member waits for the longer of the
deployment's retention period and 1.5 times the maturity period. Public
Preprod and rehearsal require at least 15 days. The runtime and finalized
deployment must agree on the period.

A queue row whose lifetime crosses the final boundary keeps its block,
including the root carrying the confirmed header. An undecodable queue
output suspends deletion. Expiry uses L1 slots and the cached slot length.
Each prune step expires at most 32 blocks and stops at the first queue
reference. A member catching up after downtime releases the lock between
steps so it can sign new blocks while it clears the backlog.
A file stays while another held block, collection or backfill needs it.
Holds, expiry and file releases take the same PostgreSQL write lock. Two
headers can share a blob, so a concurrent hold must not transfer its last
in-memory reference to a new row while expiry is deciding to unlink the
file. The lock allows concurrent reads. After a hold moves the files the
member asynchronously rechecks references it releases, including a file
that expiry kept for that hold during its moves.

## Public retained-DA listener

The separate `midgard-public-retained-da` process serves only
`manifest-by-header` and `blob-by-id`. It accepts Noise-authenticated peers
and limits concurrent work globally and per peer. It has its own transport
identity and listener addresses. It neither signs nor joins committee gossip.

Set `DA_PUBLIC_RETAINED_DA_ENABLED=true`. The runtime and contract deployment
manifests, configured reader key, database URL and role must match the
reader profile. The reader verifies its role has only SELECT on
`committee_blocks` and `committee_block_blobs`, with no access to private or
follower tables. Grant privileges after the member creates the tables.
Mount the member's blob directory read-only and point
`DA_PUBLIC_RETAINED_DA_BLOB_STORE_PATH` at it. Keep the reader's credentials
separate from the member's writer URL, signer and responder wallet.

## Recovery and observability

- `/readyz` reports the deployment, seat, local peer ID, L1 source reasons
  and the start time of the last successful bond-pool read. During startup
  it reports the dependency or configuration that is holding progress.
- A short or withdrawing bond pool makes the member unready. Read errors
  keep the last successful result. The monitor logs changes and reports the
  first failure in each run of errors. See the
  [bond commands](../../mg-sequencer/docs/da-bond-commands.md).
- `/healthz` reports the count of missing landed headers and whether
  comparison stopped, the last observed attestation per signer, and the
  number and last reason of rejected blocks, and when the member last signed. A tick stuck beyond
  `L1_VIEW_FATAL_MS` fails health.
  `/metrics` serves readiness and these counts to Prometheus, with the time
  the member last signed; the alerts on them are in the
  [runbooks](../../../docs/operations/alerts.md). A member fault stops the process with a
  nonzero exit so the supervisor can restart it.
- A member with a dedicated funded wallet and a durable operation journal
  can answer availability challenges directly from its held block files.
  The [responder guide](availability-responder.md) covers wallet seeding,
  transaction recovery and deadline handling.
