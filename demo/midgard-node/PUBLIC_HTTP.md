# Public HTTP operator configuration

The compiled `preprod-public`, `preprod-rehearsal` and `mainnet` profiles require
authenticated release inputs before opening the API socket, and serve plain HTTP
only on a Unix socket behind a TLS ingress; the node itself does no TLS and has
no TCP listener. Explicit development/testing profiles retain their local HTTP
behavior. Public mode cannot disable configuration
loading or read secrets from a dotenv file.

`MIDGARD_CONFIG_FILE` must name an absolute, private regular YAML or JSON file. The operator,
merge, settlement and reference publisher seeds, admin key and database password
are mounted values in that configuration. Public wallet commands use
`--wallet-seed-phrase-file` (or `--seed-phrase-file` for address derivation), never a
literal seed argument. The node refuses a missing, symlinked, oversized or
nonprivate secret file. Do not put keys, seeds or passwords on the command line.

The public listener also requires these inputs:

- `HTTP_SOCKET_PATH`, an absolute socket path of at most 100 bytes whose
  directory grants no access to other users (mode 0700 or 0750). The node
  replaces a socket a killed node left there, refuses any other file, and
  makes its socket mode 0660.
- `MIDGARD_PUBLIC_RELEASE_AUTHORITY_FILE` containing the established signed
  release identity; `MIDGARD_PUBLIC_RELEASE_TRUST_ROOTS_FILE` is a separately
  configured external Ed25519 trust-root list.
- `MIDGARD_PUBLIC_RELEASE_PROVENANCE_FILE` and
  `MIDGARD_PUBLIC_FINALIZED_MANIFEST_FILE` authenticated by that signature.
- `MIDGARD_CONTRACT_DEPLOYMENT_INFO_PATH` for the actual deployment contracts.
- `MIDGARD_DEPLOYMENT_PARAMETER_REGISTRY_FILE` for retained deployment parameters
  bound by the signed provenance, and `MIDGARD_BLUEPRINT_CLASSIFICATION_FILE`
  matching its exact explicit unused-validator classifications.
- `MIDGARD_PUBLIC_HUB_ORACLE_POLICY_ID`, full forty-character
  `MIDGARD_PUBLIC_RELEASE_REVISION` and digest-pinned
  `MIDGARD_PUBLIC_NODE_IMAGE`, `MIDGARD_PUBLIC_POSTGRES_IMAGE`,
  `MIDGARD_PUBLIC_INGRESS_IMAGE` agreeing with the signed release.

Supplied revision/image strings identify expected release inputs. The release
process separately proves that the running images contain that frozen source;
configuration strings alone do not establish binary correspondence. Mounted inputs
have separate byte bounds: finalized manifest and contract deployment info 16 MiB,
parameter registry and signed authority 32 MiB, classification 128 KiB, external
trust roots 16 KiB, provenance 64 KiB. Private runtime configuration, secrets and
certificates retain 64 KiB bounds. The actual current public 120-day constructor's 525
contracts serialize to 10,057,128 B of manifest and 20,226,934 B of registry;
its 620 explicit unused-validator fixture classifications occupy 72,078 B.
These measurements calibrate framing; fixture publication outpoints and unused
reasons establish no live release approval. Acceptance separately checks genuine
signed authority/provenance, final source/images and supported adjacent refusals.

On its socket the node keys every request by `X-Midgard-Client-IP`, which the
TLS ingress replaces with the connecting address; a request without it is
refused (`E_HTTP_CLIENT_IDENTITY_UNAVAILABLE`). The socket has no network
address, so only processes that can enter its directory reach it.

Over TCP, `HTTP_TRUSTED_PROXY_PEERS` (empty by default) lists up to 64 IPv4 or
IPv6 addresses or CIDR ranges, at least /8 for IPv4 and /24 for IPv6 and with
no host bits set, such as a cloud load balancer's published ranges. Only a
peer in one of them may provide `X-Midgard-Client-IP`, and it must replace the
header with its own client address. The setting is refused together with
`HTTP_SOCKET_PATH`. Other forwarded headers have no role in quotas. Direct
requests use their actual TCP peer.

## Installed actions

Public reads are `GET /healthz`, `/readyz`, `/pipeline-status`, `/protocol-info`,
`/tx`, `/tx-status`, `/deposit-status`, `/txs`, `/utxo`, `/utxos`, `/block`.
Readonly batches are `POST /tx-status` and `POST /utxos`.
`POST /submit` and `/tx/evaluate` have their declared bounded request
envelopes. Other CLI operations have no HTTP dispatcher.

Peer routes are **POST** `/peer/txs` and `/peer/inventory`, for operators
sharing accepted L2 transactions (`L2_TX_PEERS`). Each takes
`Content-Type: application/cbor`, a canonical CBOR array of byte strings
(transactions, or 32-byte transaction ids), and two headers:
`X-Midgard-Operator-Key`, the 32-byte Ed25519 operator verification key as
lowercase hex, and `X-Midgard-Operator-Signature`, its signature over
SHA-256 of `"midgard/l2-peer/v1\0" || path || "\0" || hub-oracle policy id ||
body`. A missing or invalid signature returns 401 and a key outside the
node's on-chain active operator set returns 403. Transactions pass the
`/submit` checks, including the stateless validation checks below (a refused
one counts in `refused`), on the same check worker pool as `/submit` and under
the request's peer permit rather than a `/submit` queue slot, and are admitted
with source `peer`, a body's transactions all in one step with one answer. A
503 (full pending pool, a stopping node, or
`Peer tx check is unavailable; retry later` when no check worker answered) can
follow the admission of the body's other
transactions; the sender's next inventory offer finds the ones still
missing. `/peer/inventory` answers the ids the node neither holds in its
pending pool nor has judged.

`/tx-status` answers `committed` once a block includes the transaction, with
that block's `headerHash`, and `committedMeaning` says how the node knows:
`immutable_db_inclusion_not_confirmed_ledger_merge` when the block is one of
this node's own, `landed_block_inclusion_not_confirmed_ledger_merge` when it
is a block another operator committed and this node saw land on L1. Neither
means the merge is final: `confirmedLedgerFinalized` turns `true` once the
block is merged into the confirmed ledger and that merge is confirmation-depth
deep. A rollback that takes the landed block off L1 clears that inclusion,
and the transaction answers from the row this node still holds for it:
`pending_commit` from `processed_mempool`, `accepted` from `mempool`. Once no
rollback can reach the block's merge, the node keeps a landed-block inclusion
for as long as it keeps its own committed transactions, so the answer stays
`committed`. `/pipeline-status` lists both meanings, as an
array, under `finalityVocabulary.txStatusCommittedMeaning`.

Protected reads are `GET /stateQueue`, `/operator/status` and `/admin/session`.
They require `X-Midgard-Admin-Key`; the session response is not cacheable.
Protected mutations are **POST** `/init`, `/commit`, `/logBlocksDB` and
`/logGlobals`. GET mutations are refused before execution. Each mutation has an
empty body and no query, and carries these headers:

- `X-Midgard-Admin-Session`: the current authenticated `/admin/session` value.
- `X-Midgard-Admin-Timestamp`: current Unix milliseconds as thirteen decimal digits.
- `X-Midgard-Admin-Nonce`: thirty-two random bytes encoded as lowercase hex.
- `X-Midgard-Admin-Signature`: lowercase HMAC-SHA256 under the mounted admin key
  over `JSON.stringify(["POST", exactTarget, session, timestamp, nonce])`.

The trimmed key signs exactly those bytes. A signature is admissible within thirty
seconds of its timestamp. A nonce is claimed before execution, including failed
execution; replay returns 409, invalid signatures return 401, and a full bounded
replay table returns 503. A process restart changes the session. Do not retry a
mutation automatically: first resolve its existing durable intent/state, then
create a fresh signed request if the operation is still required.

Before admission `/submit` runs the stateless part of validation on each
transaction, once: Phase A with the node's fee rule and network, then the
expiry check. Validation does not run Phase A again; it judges the checked
transaction against the ledger. Every Phase A rejection is refused here with
400 and its code, for example `E_INVALID_SIGNATURE` for an address witness
that does not verify over the transaction id, `E_MIN_FEE` for a fee under
`MIN_FEE_A` × size + `MIN_FEE_B` (`detail` is `<fee> < <minimum>`) and
`E_NETWORK_ID_MISMATCH` for a body network id other than the node's. The
expiry check refuses with `E_VALIDITY_INTERVAL_MISMATCH` a validity interval
that ended at or before the slot 60 seconds before the node's wall clock (the
margin covers a node clock running ahead; a tx expiring inside the margin is
admitted and validation refuses it later). These checks read no database, so
they refuse even while Postgres is down, and a transaction they refuse is
never stored: submitting it again is refused again. If the node's signature
verifier is not initialised, `/submit` answers 503 with `Retry-After: 5`.

## Bounds and operator holds

JSON bodies are at most 64 KiB. A proof submission or evaluation body is one V1
envelope around at most one largest transaction: 295,048 B (the transaction bound
plus seven envelope bytes); a larger declared length gets 413 before the body is
read, and a `/submit` without `Content-Length` gets 411. Every `/submit` refusal
is counted in `submit_refusal_count{reason}` on `/metrics`; its log line is
sampled to the first refusal of each reason per second, which also says how many
went unlogged since the previous line. The envelope decode and the submission
check run on a pool of worker threads apart from the validation workers
(`SUBMIT_INGRESS_WORKER_POOL_SIZE`, default the machine's cores less two,
between 4 and 8); the main thread only reads the
body and hands it over. A `/submit` request holds a slot of that pool's queue
from the body read to the verdict: `SUBMIT_INGRESS_WORKER_QUEUE` slots
(default 256) and `SUBMIT_INGRESS_MAX_IN_FLIGHT_BYTES` bytes. The node's
HTTP ingress lets that many `/submit` requests run at once, apart from the 64
in flight the other public routes share, so reads never take a submission's
slot and a burst of submissions never takes a read's. A full queue answers 503
`Submit ingress capacity is full; retry later` (reason `submit_capacity`). A
check worker that crashes or stalls is replaced; the requests it held, and any
that arrive while no worker is running, get 503 `Submit check is unavailable;
retry later` (reason `submit_check_unavailable`).

The same workers check every `/peer/txs` transaction, and each node checks
every transaction of the cluster once (its own users' through `/submit`, the
rest as its peers forward them), so size `SUBMIT_INGRESS_WORKER_POOL_SIZE` for
the cluster's TPS, not this node's share. One worker checks, by transaction
shape (inputs/outputs; the stateless checks and the commit material):

| Shape | Worker time per tx | Txs a second per worker |
| ----- | ------------------ | ----------------------- |
| 1/2   | 0.38 ms            | about 2,600             |
| 4/4   | 0.72 ms            | about 1,400             |
| 16/16 | 2.32 ms            | about 430               |

Eight workers check about 11,000 4-in/4-out txs a second. Give the pool one
more worker than cluster TPS ÷ per-worker rate, on cores the validation
workers do not need.

A `/peer/txs` body holds at most one largest transaction
(about 288 KiB) and a `/peer/inventory` body at most 20,000 ids (about 664 KiB); peer
bodies are read under an ingress pool of their own, apart from `/submit`'s, and a
peer body of unknown length holds only the larger of those two bounds against the
shared ingress byte budget. Peers and users never hold each other's permits or
rate tokens, but their admissions share the pending pool: a peer
burst that fills it makes `/submit` answer 503 until it drains, and the reverse.

The pending pool holds, in the node's memory, every transaction the node
acknowledged and has not judged yet. `/submit` and `/peer/txs` answer from it
with no database work: a 202 means the node took the transaction, not that it
is stored. Validation takes transactions from the pool oldest first and stores
each verdict (an accepted transaction in the mempool, a rejected one as a
rejection); only then does the transaction leave the pool. The one exception
is a transaction another operator forwarded that this node's ledger cannot
judge yet: it leaves the pool with no verdict stored, and the operator offers
it again. A node that crashes
or restarts loses the transactions it acknowledged and had not judged, so a
client that needs certainty resubmits until `/tx-status` shows the
transaction. A graceful stop refuses new transactions with 503 `The node is
stopping; submit to it again later`, keeps judging what the pool holds for up
to ten seconds, and logs the id of every transaction it lost.

The pool is bounded by transactions (`PENDING_POOL_MAX_TXS`, default 300,000:
60 s at 5,000 TPS) and by bytes (`PENDING_POOL_MAX_BYTES`, default
1,200,000 KiB: 4 KiB per transaction), counting each transaction's bytes and
the commit material its check derived. Both defaults are provisional until a
throughput measurement of the node sets them. `/submit` sheds first: it
answers 503 once the pool reaches 80 % of either bound, and its 503 body names
that 80 % share as `maxBacklog` or `maxBacklogBytes`. `/peer/txs` keeps
admitting until the full bound, so transactions other operators forward still
land while users are shed. `/readyz` reports `queue_depth_exceeded` once the
pool passes 95 % of `PENDING_POOL_MAX_TXS`, so `/submit` sheds well before
load balancers drain the node, and they drain it just before peers fill the
pool.

A duplicate is recognized by its full hash and costs no room, so it still
answers 200 while the pool is full; the same id with different witnesses
answers 409. The pool answers this way for the transactions it holds and for
the last 1,048,576 it judged; the `status` of a duplicate is the one the pool
knows, so read `/tx-status` for the current one. A transaction the pool no
longer remembers (after a restart, or once newer verdicts displaced it) is
taken as new: one the node already accepted then answers 409 `E_INPUT_SPENT`
because its inputs are spent, and one validation rejected is judged and
rejected again.

First seen wins on inputs: each pending transaction claims the inputs it
spends, from the moment it is acknowledged until its verdict, and a `/submit`
transaction spending an input that another pending transaction claimed answers
409 with `{"error": "E_INPUT_SPENT", "reason": "claimed", "spentBy": <txId>,
"outRef", "txId", "message"}`. One whose input is neither in the node's ledger
nor produced by a pending transaction answers the same 409 with `"reason":
"not_in_ledger"` (the input is spent, or this node has not seen it yet). The
duplicate check comes first, so resubmitting a pending transaction still
answers 200. Before treating a 409 `E_INPUT_SPENT` as a failure, read
`/tx-status` for the transaction: it may itself be the one that spent the
input. The node never evicts or replaces an acknowledged transaction for a
later spender. A claim stays across a validation retry and goes at the
verdict. Transactions from
`/peer/txs` are never refused for their inputs. The check reads the node's
ledger without waiting for validation, and refuses on the ledger only once the
node has loaded it.

The `peer` rate class (per client: burst 40, 20 a second) has no global
bucket, because it is charged before the signature is checked. 20 a second
lets one sending operator forward 5,000 TPS of 4-in/4-out transactions: a full
`/peer/txs` body holds 347 of them (845 B each), so 14.4 bodies a second, plus
about 0.75 inventory pages a second (15 pages of 20,000 ids for a 300,000-tx
backlog, offered on each L1 advance). Targets
are at most 2 KiB and responses at most 1 MiB.
Pages use `limit` (default 25, maximum 100) and an exclusive lowercase hex `cursor`;
`nextCursor` is null at the end. Address-history and block cursors are transaction
IDs; UTXO cursors are the canonical thirty-eight-byte ledger references. State-queue
cursors bind both queue order and authenticated follower view; a changed view
returns 409, requiring a new first page.

SQL reads reserve 64 KiB of each response for JSON framing and out-reference keys,
leaving 480 KiB of stored payload before hex encoding. A page stops before a byte
barrier and resumes from the last returned key. An oversized first row or an
out-reference batch exceeding that payload budget returns
`E_HTTP_READ_DATA_LIMIT` with status 503; rows are never silently skipped. The
CLI splits only that explicit batch refusal, sequentially, under its existing
10,000-reference and sixty-second query limits. A single oversized row remains
an operator hold. Transaction status reads fetch presence/status metadata rather
than transaction or proof-material blobs. Public status and submission errors
preserve authoritative rejection codes and identifiers while suppressing arbitrary
upstream diagnostic text; explicit testing/private profiles retain that text.

Per-client, per-prefix and global rates, concurrent requests and weighted
bodies are bounded before parsing/evaluation. A client is an IPv4 address or an
IPv6 /56, and a submission is charged per transaction: 50 a second per client
with a burst of 200, and 500 a second per IPv4 /24 or IPv6 /48. Submissions
have no global rate; load shedding bounds the total. The public classes keep
their buckets in fixed hashed arrays, so memory does not grow with the number
of clients and no client is evicted or refused for lack of room. A rate refusal returns 429 with `E_HTTP_RATE_LIMITED`
and `Retry-After` in seconds until every refusing bucket has a token again; full
capacity returns 503 with `Retry-After: 5`. A 429, 503 or 409 keeps the
connection, so the client can retry on it; other refused POSTs (malformed,
oversized, unauthorized) close it. Health, readiness and admin routes
have their own small client table, concurrency budget and database connections, so
public traffic cannot refuse them. Classes, defaults and the
`HTTP_RATE_LIMIT_*` variables are in the docs-site server HTTP API page; public
profiles refuse `HTTP_RATE_LIMIT_ENABLED=false`.
Advisory evaluation never enters the production worker queue, and pools with fewer
than two workers refuse it. HTTP reads use a separate four-connection database
pool with fail-fast request quotas, three permits for public reads and one for
readiness and admin reads, preserving production SQL pools.

## Full-stack composition

The `e2e-stack` command deploys and runs a preprod-public node when its `.env`
names `MIDGARD_DEPLOYMENT_PROFILE=preprod-public` and its stack configuration has
a `public` section. The operator steps are in the docs-site page
`operators/node/preprod-public-deploy`. The stack:

- runs the release's digest-pinned node and Postgres images, as the
  host user that owns the private files;
- writes the node's secrets and DA identity to a private generated
  `MIDGARD_CONFIG_FILE` in its run directory, keeps them out of the container
  environment, and mounts the trust-root and release files;
- gives the node the Cardano socket at `/ipc/node.socket`, its configuration
  at `/cardano-config/config.json` and the image's own L1 transport binary;
- authenticates the release before it starts the node, and stops with the
  files to sign when it does not verify yet.

The stack always runs the TLS ingress, configured by
`scripts/public-ingress.mjs`: a digest-pinned nginx that holds the TLS
certificate and key and forwards plain HTTP, over keepalive connections, to the
node's socket. The socket lives in a run-directory folder of mode 0700, owned
by the host user both containers run as, and mounted only into those two. The
ingress has a Docker network of its own and no route to the node over TCP; the
node publishes no API port. The ingress caps `/submit` and `/tx/evaluate`
bodies at the node's submission limit (295,048 bytes), caps each address at 4
requests in flight, and rate limits only the health, readiness and admin
routes; the node's limiter decides submit and read routes. On `/submit`,
`/tx/evaluate` and `/peer/*` it reads the whole body (spooling past its memory
buffer to a temp file) before it passes the request on, so a slow upload holds
no node slot and the node always gets the body's `Content-Length`; a chunked
body over the cap gets 413 from the ingress. Its own refusals are
JSON with `Retry-After`, using the node's error codes. `public.ingressHostPort`
adds an extra host port for it. No Docker socket is mounted.

A started stack does not prove load headroom, block production under load or
live Preprod acceptance; those gates run on the final composed release.

The separate explicit framing gate uses retained genuine constructor measurements:

```sh
MIDGARD_PUBLIC_FRAMING_MEASUREMENT_FILE=/absolute/measurement.json \
  node ../../scripts/contrib.mjs test --package midgard-node \
  --config vitest.public-http-framing.config.mjs \
  --file tests/public-http-release-framing.acceptance.test.ts
```

It refuses absent inputs and checks their declared byte hashes, actual large files,
exact per-artifact envelope and adjacent refusal. Ordinary CI does not collect
this manual gate. It proves mounted framing of the real public constructor roster;
signature, SDK reconstruction, running public image and live gates remain separate.
