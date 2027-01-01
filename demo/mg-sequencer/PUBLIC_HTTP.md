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
  `MIDGARD_PUBLIC_INGRESS_IMAGE`, `MIDGARD_PUBLIC_READ_IMAGE` agreeing with the
  signed release.

Supplied revision/image strings identify expected release inputs. The release
process separately proves that the running images contain that frozen source;
configuration strings alone do not establish binary correspondence. Mounted inputs
have separate byte bounds: finalized manifest and contract deployment info 16 MiB,
parameter registry and signed authority 32 MiB, classification 128 KiB, external
trust roots 16 KiB, provenance 64 KiB. Private runtime configuration, secrets and
certificates retain 64 KiB bounds. With an extended 120-day test profile, the
525-contract fixture produced a 10,057,128 B manifest and a 20,226,934 B
registry. Its 620 explicit unused-validator classifications occupied 72,078 B.
These measurements calibrate framing; fixture publication outpoints and unused
reasons establish no live release approval. Acceptance separately checks genuine
signed authority/provenance, final source/images and supported adjacent refusals.

On its socket the node keys every request by `X-Midgard-Client-IP`, which the
TLS ingress replaces with the connecting address; a request without it is
refused (`E_HTTP_CLIENT_IDENTITY_UNAVAILABLE`). The socket has no network
address, so only processes that can enter its directory reach it.

Over TCP, `HTTP_TRUSTED_PROXY_PEERS` (empty by default) lists up to 64 IPv4 or
IPv6 addresses or CIDR ranges, at least /8 for IPv4 and /24 for IPv6 and with
no host bits set, such as a cloud load balancer's published ranges or a
co-located `mg-node` RPC frontend. Only a peer in one of them may provide
`X-Midgard-Client-IP`, and it must replace the header with its own client
address. The setting is refused together with `HTTP_SOCKET_PATH`. Other
forwarded headers have no role in quotas. Direct requests use their actual TCP
peer.

When `HTTP_TRUSTED_PROXY_PEERS` includes a loopback address (`127.0.0.0/8` or
`::1`), local `GET /healthz`, `GET /readyz`, and `GET /pipeline-status` probes
that omit `X-Midgard-Client-IP` fall back to the loopback socket peer so local
liveness/readiness monitors keep working; malformed headers and all other routes
(including `POST /submit` and `GET /protocol-info`) remain fail-closed.

When fronting `mg-sequencer` with `mg-node` (`demo/mg-node`), pair them so
users are not collapsed into one proxy IP rate bucket:

1. Start `mg-node` with `--forward-client-ip` (and on Linux optionally
   `--submit-local-address 127.0.0.2` when co-located on loopback so direct
   `127.0.0.1` clients stay untrusted).
2. Add the `mg-node` egress IP/CIDR (e.g. `127.0.0.2` or private subnet) to
   `mg-sequencer`'s `HTTP_TRUSTED_PROXY_PEERS`.
3. If `mg-node` itself sits behind a TLS reverse proxy (Nginx, Envoy,
   Cloudflare), pass `--trusted-proxy-peers <cidrs>` (or set
   `MG_NODE_TRUSTED_PROXY_PEERS`) on `mg-node` so it resolves client IPs
   right-to-left from `X-Forwarded-For` / `X-Real-IP` / `X-Midgard-Client-IP`
   before forwarding `X-Midgard-Client-IP` upstream. Untrusted callers cannot
   spoof these headers.

## Installed actions

Public reads are `GET /healthz`, `/readyz`, `/pipeline-status` and
`/protocol-info`. `POST /submit` has its declared bounded request envelope, and
`POST /submit/batch` accepts canonical CBOR V1 batches (up to 512 transactions,
1 MiB uncompressed for direct public callers with `Content-Type:
application/vnd.midgard.v1.batch+cbor`, or up to 2 MiB uncompressed for
authenticated trusted `mg-node` proxies with per-transaction client IP
attribution via `application/vnd.midgard.v1.proxy-batch+cbor`, optionally
`Content-Encoding: zstd` with strict native decompression bounds).
UTxO, tx-status and evaluate queries are served by mg-node (`demo/mg-node`,
default port 3002). Other CLI operations have no HTTP dispatcher.

Protected reads are `GET /stateQueue`, `/operator/status` and `/admin/session`.
They require `X-Midgard-Admin-Key`; the session response is not cacheable.
Protected mutations are **POST** `/init`, `/commit` and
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

A `/submit` body is one V1 envelope around at most one largest transaction: 295,048 B (the transaction bound
plus seven envelope bytes); a larger declared length gets 413 before the body is
read, and a `/submit` without `Content-Length` gets 411. Every `/submit` refusal
is counted in `submit_refusal_count{reason}` on `/metrics`; its log line is
sampled to the first refusal of each reason per second, which also says how many
went unlogged since the previous line. The envelope decode and the submission
check run on a pool of worker threads apart from the validation workers
(`SUBMIT_INGRESS_WORKER_POOL_SIZE`, default the machine's cores less two,
between 4 and 32); the main thread only reads the
body and hands it over. A `/submit` request holds a slot of that pool's queue
from the body read to the verdict: `SUBMIT_INGRESS_WORKER_QUEUE` slots
(default 512) and `SUBMIT_INGRESS_MAX_IN_FLIGHT_BYTES` bytes. The node's
HTTP ingress lets that many `/submit` requests run at once, apart from the 64
in flight the other public routes share, so reads never take a submission's
slot and a burst of submissions never takes a read's. A full queue answers 503
`Submit ingress capacity is full; retry later` (reason `submit_capacity`). A
check worker that crashes or stalls is replaced; the requests it held, and any
that arrive while no worker is running, get 503 `Submit check is unavailable;
retry later` (reason `submit_check_unavailable`).

The same workers check every peer gossip transaction, and each node checks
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
workers do not need. Auto-sizing clamps `SUBMIT_INGRESS_WORKER_POOL_SIZE` to `[4, 32]` (cores less
two) and `VALIDATION_WORKER_POOL_SIZE` to 4; dedicated hosts targeting higher
concurrency can still override both variables explicitly.

The pending pool holds, in the node's memory, every transaction the node
acknowledged and has not judged yet. `/submit` answers from it
with no database work: a 202 means the node took the transaction, not that it
is stored. Validation takes transactions from the pool oldest first and stores
each verdict (an accepted transaction in the mempool, a rejected one as a
rejection); only then does the transaction leave the pool. The one exception
is a transaction another operator forwarded that this node's ledger cannot
judge yet: it leaves the pool with no verdict stored, and the operator offers
it again. A node that crashes
or restarts loses the transactions it acknowledged and had not judged, so a
client that needs certainty resubmits until `/tx-status` on mg-node shows the
transaction. A graceful stop refuses new transactions with 503 `The node is
stopping; submit to it again later` (and `/readyz` reports
`pending_pool_stopping`), keeps judging what the pool holds across up to
`VALIDATION_DRAIN_LOOPS` workers for up to ten seconds, and logs the total count
and bytes plus a bounded sample of lost transaction ids if any remain.

The pool is bounded by transactions (`PENDING_POOL_MAX_TXS`, default 50,000:
10 s at 5,000 TPS, sized to drain within the 10 s stop window) and by bytes
(`PENDING_POOL_MAX_BYTES`, default 200,000 KiB: 4 KiB per transaction),
counting each transaction's bytes and the commit material its check derived.
`/submit` sheds first: it
answers 503 once the pool reaches 80 % of either bound, and its 503 body names
that 80 % share as `maxBacklog` or `maxBacklogBytes`. Peer gossip keeps
admitting until the full bound, so transactions other operators forward still
land while users are shed. `/readyz` reports `queue_depth_exceeded` once the
pool passes 95 % of `PENDING_POOL_MAX_TXS`, so `/submit` sheds well before
load balancers drain the node, and they drain it just before peers fill the
pool.

A duplicate is recognized by its full hash and costs no room, so it still
answers 200 while the pool is full; the same id with different witnesses
answers 409. The pool answers this way for the transactions it holds and for
the last 1,048,576 it judged; the `status` of a duplicate is the one the pool
knows, so read `/tx-status` on mg-node for the current one. A transaction the pool no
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
`/tx-status` on mg-node for the transaction: it may itself be the one that spent the
input. The node never evicts or replaces an acknowledged transaction for a
later spender. A claim stays across a validation retry and goes at the
verdict. Peer gossip transactions are never refused for their inputs. The check reads the node's
ledger without waiting for validation, and refuses on the ledger only once the
node has loaded it. If the ledger view is undergoing a full reload, or a key is
marked stale or absent while a canonical recompute runs, `/submit` refuses with
retryable 503 `{"error": "E_LEDGER_VIEW_RELOADING", "txId", "outRef", "message"}`
and `Retry-After: 1` (reason `ledger_view_reloading`) rather than failing open
with 202 or issuing a false 409; known-present UTxOs continue answering 202
during canonical recompute windows.

Targets are at most 2 KiB and responses at most 1 MiB. `/stateQueue` pages use
`limit` (default 25, maximum 100) and an exclusive lowercase hex `cursor`;
`nextCursor` is null at the end. Its cursors bind both queue order and
authenticated follower view; a changed view returns 409, requiring a new first
page.

Per-client, per-prefix and global rates, concurrent requests and weighted
bodies are bounded before parsing. A client is an IPv4 address or an
IPv6 /56, and a submission is charged per transaction: 50 a second per client
with a burst of 200, and 500 a second per IPv4 /24 or IPv6 /48. Submissions
have no global rate; load shedding bounds the total. The public classes keep
their buckets in fixed hashed arrays, so memory does not grow with the number
of clients and no client is evicted or refused for lack of room. A rate refusal returns 429 with `E_HTTP_RATE_LIMITED`
and `Retry-After` in seconds until every refusing bucket has a token again; full
capacity returns 503 with `Retry-After: 5`. A 429, 503 or 409 keeps the
connection, so the client can retry on it; other refused POSTs (malformed,
oversized, unauthorized) close it. Health, readiness and admin routes
have their own small client table and concurrency budget, so
public traffic cannot refuse them. Classes, defaults and the
`HTTP_RATE_LIMIT_*` variables are in the docs-site server HTTP API page; public
profiles refuse `HTTP_RATE_LIMIT_ENABLED=false`.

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
`scripts/public-ingress.mjs`: a digest-pinned nginx with HTTP/2 enabled
(`listen 8443 ssl; http2 on;`, `worker_processes auto;`, upstream `keepalive 256`)
that holds the TLS certificate and key and forwards plain HTTP, over keepalive
connections, to the node's socket. The socket lives in a run-directory folder of
mode 0700, owned by the host user both containers run as, and mounted only into
those two. The ingress has a Docker network of its own and no route to the node
over TCP; the node publishes no API port. The ingress caps `/submit` bodies at
the node's submission limit (295,048 bytes) and `/submit/batch` bodies at 2 MiB,
caps each untrusted address at `CLIENT_ACTIVE_MAX` (16) requests in flight while
exempting explicitly configured `trustedProxyCidrs` (`MIDGARD_PUBLIC_INGRESS_TRUSTED_PROXY_CIDRS`)
from `limit_conn` so `mg-node` edge fleets can multiplex coalesced batches,
samples 2xx/3xx `/submit` and `/submit/batch` stdout access logs by default
(configurable via `MIDGARD_PUBLIC_INGRESS_ACCESS_LOG` while retaining all 4xx/5xx
logs and stderr warnings), and rate limits the health, readiness and admin
routes per client, which behind a trusted proxy is the one it names in
`X-Midgard-Client-IP`; the node's limiter decides submit routes. L2 reads and `/tx/evaluate`
go to the stack's own `mg-node`, over a second socket, at 30 reads and 2
evaluations a second per address, since `mg-node` limits no client itself. On `/submit` and
`/submit/batch` it reads the whole body (spooling past its 256 KiB memory
buffer to a temp file) before it passes the request on, so a slow upload holds
no node slot and the node always gets the body's `Content-Length`; a chunked
body over the cap gets 413 from the ingress. Its own refusals are
JSON with `Retry-After`, using the node's error codes. `public.ingressHostPort`
adds an extra host port for it. No Docker socket is mounted.

A started stack does not prove load headroom, block production under load or
live Preprod acceptance; those gates run on the final composed release.
