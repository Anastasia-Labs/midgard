# Availability challenge commands

The `availability-challenge` command group exposes `prepare`, `open`,
`respond`, `settle`, `close`, `timeout`, `status` and `recover`. All actions use the verified finalized
deployment manifest and local canonical Kupmios source. Mutation commands use
the same SDK builders and durable operation executor as the watcher and committee
responder.

Build from `demo/mg-sequencer` using `pnpm run build`. Inspect the group with
`node dist/index.js availability-challenge --help` and each action with
`node dist/index.js availability-challenge open --help`.

Every action requires these flags:

```sh
node dist/index.js availability-challenge status \
  --manifest /var/lib/midgard/contract-deployment-info.json \
  --journal /var/lib/midgard/availability/actor.sqlite \
  --header-hash "$HEADER_HASH" \
  --wallet-seed-env AVAILABILITY_ACTOR_SEED
```

`HEADER_HASH` is the 28-byte header hash in lowercase hexadecimal. Load the
dedicated actor mnemonic into the named environment variable through your secret
manager. Fund its enterprise address; the CLI selects an enterprise wallet to
match the challenge's payment-key funding and refund addresses. The actor
payment credential must differ from the configured operator, merge and
reference deployment wallets.
The commands are tools, not a role: they never read the node's follower store.
Choose the L1 access with `--l1` (or `L1_ACCESS`):

- `--l1 kupmios` (`L1_KUPO_URL`, `L1_OGMIOS_URL`) runs every action. Kupo and
  Ogmios supply the chain history the commands need: the inclusion of each
  operation, foreign spends and retained outputs.
- `--l1 node` (the default when `L1_NODE_SOCKET_PATH` is set) and
  `--l1 blockfrost` are refused, `status` included, before the manifest is
  read: the local ledger holds no transaction history, and no history reader
  is built for Blockfrost. The refusal names `--l1 kupmios`.

The journal must have a canonical absolute path on durable storage. Processes
using the same actor wallet must share that journal. Keep it across restarts:
the executor records exact signed transactions before submission, reconciles
ambiguous submission, and retains input reservations until finality or proven
expiration. `recover` reconciles that actor's journal for the deployment before
new work. It can report operations for other headers handled by the same actor.
An intent whose inputs were all spent by another transaction, such as a rival
Timeout of the same header, expires only once that spend is verified from the
spending transaction's own bytes, read from chain history. Opening recovers the
committed availability commitment from the `CommitBlockHeader` transaction
through chain history and checks its hash against the queue node's immutable
`da_commitment`. Opening a
challenge starts that header's workflow, which lasts until its terminal
transaction reaches finality. The same actor wallet may open challenges on other
headers of the same deployment meanwhile; the journal refuses operations for a
different deployment while any workflow is live.

Add the following flags to the common arguments for each mutation:

| Action    | Additional arguments and behavior                                                                                                                                                                                                                                                                                                                                                                                                                                           |
| --------- | --------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| `prepare` | No further arguments. Pays the actor three ADA-only coins with no datum, spending only its coins that carry no datum or reference script, token-bearing ones included: output 0, an exact opening input (bond, record, maximum opening fee, and any `Challenged` queue-node min-ADA top-up); output 1, the workflow collateral; output 2, the removal working capital. Spent tokens return as change. Reports the three output references and amounts.                      |
| `open`    | `--collateral-out-ref <txHash#index>` and `--funding-out-ref <txHash#index>`. The funding coin must be owned by the challenger and cover the configured challenger bond, challenge record lovelace, maximum opening fee, and any `Challenged` queue-node min-ADA top-up (either exact ADA-only, or larger with surplus covering change min-ADA for any returned tokens). The command recovers the commitment from chain history and checks its hash against the queue node. |
| `respond` | `--collateral-out-ref <txHash#index>` and `--payload-file <path>`. Reads the exact retained envelope bytes, verifies their frozen commitment, and publishes one next chunk. Optional `--tranche-index <0..15>` selects an active tranche.                                                                                                                                                                                                                                   |
| `settle`  | `--collateral-out-ref <txHash#index>`. Settles the next ordered completed tranche, or an unfinished tranche after the strict response deadline.                                                                                                                                                                                                                                                                                                                             |
| `close`   | `--collateral-out-ref <txHash#index>`. Closes a fully answered challenge and preserves the frozen refund beneficiaries.                                                                                                                                                                                                                                                                                                                                                     |
| `timeout` | `--collateral-out-ref <txHash#index>`, plus `--funding-out-ref <txHash#index>` when descendant pruning or head removal needs actor fee funding. Advances one required step: expired tranche settlement, unavailable timeout, descendant pruning or final head removal.                                                                                                                                                                                                      |

Collateral is explicit plain ADA owned by the dedicated actor; it must not
overlap spending inputs. The unavailable timeout slashes the DA bond pool: it
takes one DA bond, or the whole backing when less is left, pays the penalty
share as fee and the rest to the challenger. Its exact fee is that penalty
share plus the challenger's own fee contribution, which is at most
`maxTimeoutFeeLovelace`. The pool and the challenger reserve pay it; the actor
wallet adds no input and receives no change. Its collateral must hold at least
the ledger collateral percentage (150% on Cardano) of `daSlashPenaltyLovelace +
maxTimeoutFeeLovelace`. The queue node's rent goes to the actor's base address,
because the builder refuses to merge it into the protected challenger refund.
Output references use a lowercase 32-byte transaction hash and canonical decimal
output index. Live reference role NFTs, script hashes,
withdrawal registrations, transaction budgets and protocol deadlines are checked
before submission.
Opening and removal also require enough unreserved plain ADA in the actor wallet
to pay the current descendant removal path and leave minimum change. The
challenger bond, challenge record lovelace and opening fee are additional to that
reserve. The check excludes collateral and reservations from every deployment in
the shared journal; a longer queue can require additional funds before timeout
proceeds.

## Settling after queue removal

An earlier timeout or a fraud correction can remove a challenged header
before its own response deadline. The removal transaction marks the
challenge terminal as detached and preserves its balance. Retain the
original challenge asset name from the Open transaction.

Pass both `--header-hash` and `--detached-challenge-asset-name` to
`status` to inspect the detached record. The asset name is the 32-byte
DACH token name in lowercase hexadecimal, without the policy ID.
The same header hash alone can identify a later queue entry.

Use those same two identifiers for `settle` and `close`. Finish each
tranche in order, respecting the existing response deadline. Once all
tranches settle, `close` returns the remaining reserve and record rent
less the close fee to the original challenger, including when a tranche
expired. The detached workflow needs collateral and no removal funding.
It never debits the pool. The `timeout` command also chooses `close`
for a fully settled detached challenge.

## Challenging from any wallet

`open` needs a challenger-owned funding input (covering bond, record, fee, and
any queue-node min-ADA top-up, with optional change), plain-ADA collateral, and
plain-ADA working capital. A wallet holding only token-bearing coins (or
fragmented coins) can prepare all three in one transaction:

1. Run `prepare` for the header. Wait for it to be included.
2. Run `open --funding-out-ref <output 0> --collateral-out-ref <output 1>`.
3. Pass the same `--collateral-out-ref <output 1>` to every later `settle`,
   `close` or `timeout`. A valid step never spends collateral, and output 1
   covers the largest fee of any step.
4. When `timeout` prunes descendants or removes the head, add
   `--funding-out-ref <output 2>`.

The working capital is sized to the queue at preparation time. If the queue
grows before removal, the opening and removal checks refuse with the missing
amount; top the wallet up with ADA-only coins.

The watcher does not prepare from token-bearing coins: its wallet needs
plain-ADA collateral and working capital, so an operator whose watcher wallet
holds only token-bearing coins runs `availability-challenge prepare` first
with the watcher's seed.

Each invocation advances at most one transaction. Repeated `respond`, `settle`
or `timeout` invocations first reconcile prior intent and then continue from
authenticated on-chain progress. An included transaction can permit the next
step while its reservations remain until finality. Pending or uncertain work is
reported without constructing a replacement transaction.

`status` reports the canonical point, the challenge record, response deadline,
DA bond pool state and backing, ordered tranche progress, queue availability and
unfinalized operation metadata. To read, top up or withdraw from the pool
itself, use the [DA bond pool commands](da-bond-commands.md).
It does not submit transactions or disclose stored signed CBOR. Canonical-source
disagreement or rollback interrupts mutation and requires recovery against the
current authenticated chain.

For an offline inventory across every actor, deployment and stored state, use
[availability journal holds](availability-journal-commands.md). Its stored-row
inventory carries no canonical clearing authority.
