# midgard-user-cli

`midgard-user` submits a user's own Midgard deposits and withdrawals. It signs
with the user's wallet and talks to L1 only through the user's own indexer
(Kupmios or Blockfrost), never through an operator node's ledger state. A
withdrawal also reads one committed L2 output from a Midgard node's public HTTP
API.

Each submission is named by `--submission-id`. The tool records what it signed
before broadcasting it, so if it is interrupted (crash, timeout, closed
terminal) you rerun the same command with the same id. The rerun follows the
recorded transaction to the end, and builds a new one only after the last one
has expired unseen. It never builds a second transaction while one may still
land.

The submission logic itself is `submitDepositProgram` and
`submitWithdrawalProgram` in `@al-ft/midgard-sdk`. This package adds the
command line, the file record and the provider setup.

## Commands

```sh
midgard-user deposit  [--submission-id ID] --l2-address ADDR --lovelace N [options]
midgard-user withdraw [--submission-id ID] --l2-out-ref TXHASH#INDEX|--select-lovelace N|--all \
                      --l1-address ADDR --node-endpoint URL [options]
midgard-user claim-payout (--submission-id ID | --withdrawal-event-id HEX) \
                          (--node-endpoint URL | --da-payload-file PATH --committed-header PATH \
                           --header-hash HEX | --proof-file PATH) \
                          SEED [--dry-run] [--json]
midgard-user status   (--submission-id ID --kind deposit|withdrawal | --list) [options]
midgard-user config   init|show [options]
midgard-user address  (--manifest PATH | --network NETWORK) SEED [--json]
midgard-user balance  --node-endpoint URL (--address ADDR | SEED) [--json]
midgard-user send     --node-endpoint URL --to ADDR --lovelace N SEED [--wait] [--json]
```

`SEED` is one seed source (below). `address` prints the wallet's Cardano
address, where to fund it on L1 or receive L2 transfers. `balance` asks the
node (`GET /utxos`) for an address's L2 lovelace, native assets and outputs,
each as the `txHash#index` that `withdraw --l2-out-ref` takes. `send` builds,
signs and submits an ordinary L2 transfer (`--asset` adds native assets;
`--submit-endpoint` names another `/submit`), and with `--wait` polls
`/tx-status` until the node accepts or commits it. These three keep no record.

`claim-payout` permissionlessly settles a finalized L1 withdrawal order in a
single atomic L1 transaction (or refunds an invalid withdrawal), with zero
sequencer dependency. It takes `--submission-id` (reading the event id from the
local record) or `--withdrawal-event-id`, plus a proof source:

- `--node-endpoint <url>`: fetches withdrawal counted-MPF membership proofs and
  confirmed-state MMR block proofs from any `mg-node` (`GET /withdrawal-status`);
- `--da-payload-file <path>`: computes withdrawal counted-MPF proofs 100%
  offline from the block's DA bytes, the blobs concatenated in manifest order. It
  needs `--committed-header <path>`, the block's header CBOR from its
  state-queue node on L1, and `--header-hash <hex>`, the hash that header
  must have; the proof's leaf roots come from that header;
- `--proof-file <path>`: loads a standalone JSON proof file (zero `mg-node`
  required).

Every withdrawal proof is cryptographically verified locally against the on-chain
`ConfirmedState.mmr_root` before any transaction is built or signed. If the
reserve lacks required assets or is fragmented, `claim-payout` automatically
absorbs confirmed deposits (`inclusion_time <= ConfirmedState.end_time`, zero
MPF proof required) or consolidates reserve UTxOs before submitting the atomic
direct-settlement transaction. `--dry-run` verifies the proof and reports
readiness and any reserve deficit without submitting.

`config init` saves non-secret defaults (manifest, L1 provider, node endpoint,
record directory and where the seed phrase is kept) to
`~/.midgard/user-context.json`, or the file `--context` or
`MIDGARD_USER_CONTEXT` names; later commands read them, and an explicit option
or its environment variable wins. `config show` prints the file.

`status` only reads. `--list` prints every recorded submission without
contacting L1. Otherwise it prints the recorded attempts, each transaction's L1
status, the indexer's slot and one of four verdicts:

- `confirmed`: a recorded transaction is on chain;
- `in-flight`: the latest transaction may still land;
- `dead`: the latest transaction expired unseen, so a rerun builds a new one;
- `no-attempts`: nothing was signed yet.

### Options shared by every command

| Option                       | Environment fallback           | Meaning                                            |
| ---------------------------- | ------------------------------ | -------------------------------------------------- |
| `--submission-id <id>`       |                                | 1 to 128 characters; names the request (see below) |
| `--manifest <path>`          | `MIDGARD_DEPLOYMENT_MANIFEST`  | the deployment manifest (its identity is checked)  |
| `--l1 kupmios\|blockfrost`   | `L1_ACCESS`                    | which indexer to use                               |
| `--kupo-url`, `--ogmios-url` | `L1_KUPO_URL`, `L1_OGMIOS_URL` | Kupmios endpoints                                  |
| `--blockfrost-url`           | `L1_BLOCKFROST_URL`            | Blockfrost endpoint (named networks only)          |
| `--blockfrost-project-id`    | `L1_BLOCKFROST_PROJECT_ID`     | Blockfrost project id                              |
| `--record-dir <path>`        | `MIDGARD_USER_RECORD_DIR`      | record root, default `~/.midgard/user-submissions` |
| `--json`                     |                                | print the result as one JSON object                |

The L1 network and slot mapping come from the manifest. `deposit` and
`withdraw` generate a submission id and print it when `--submission-id` is
omitted; pass that id to resume the request.

### Wallet and time options (`deposit`, `withdraw`)

Give exactly one seed source:

- `--wallet-seed-phrase-env NAME` reads the phrase from the environment
  variable `NAME`;
- `--wallet-seed-phrase-file PATH` reads it from an absolute path to a regular
  file (not a symbolic link) of mode `0600`. Group or world access is refused.

The phrase is never printed and never written to the record.

`--timeout-ms <ms>` bounds one run. The default covers two transaction
validity windows plus the deployment's event-history protection wait. When it
runs out, the transaction in flight stays recorded and the command exits 75.

### `deposit`

| Option                                | Meaning                                                    |
| ------------------------------------- | ---------------------------------------------------------- |
| `--l2-address <address>`              | the L2 recipient                                           |
| `--lovelace <n>`                      | lovelace to deposit, greater than zero                     |
| `--asset <policyId.assetName:amount>` | an additional asset; repeat for more (hex policy and name) |
| `--l2-datum <cbor>`                   | Plutus data CBOR attached to the L2 output                 |
| `--structural-lovelace <n>`           | ADA kept apart from the deposited value; quoted if omitted |
| `--wait`                              | then wait until the node reports the deposit projected     |
| `--node-endpoint <url>`               | with `--wait`, an mg-node public HTTP API                  |
| `--wait-timeout-ms <ms>`              | with `--wait`, how long to wait; default 20 minutes        |

With `--wait`, once the deposit lands the tool polls the node's
`GET /deposit-status` every 15 s until it reports the deposit `projected` (or
already `consumed`), and adds `depositStatus` to the printed outcome. When
the wait runs out it exits 75; a rerun with the same `--submission-id`
follows the landed deposit and waits again.

### `withdraw`

| Option                        | Meaning                                                                      |
| ----------------------------- | ---------------------------------------------------------------------------- |
| `--l2-out-ref <txHash#index>` | the L2 output to withdraw                                                    |
| `--all`                       | withdraw every withdrawable committed output at the wallet's address instead |
| `--select-lovelace <n>`       | withdraw the smallest withdrawable committed output holding at least `<n>`   |
| `--l1-policy <hex>`           | repeatable 28-byte L1 policy ID preimage to map a bridged L2 policy offline  |
| `--l1-address <address>`      | the L1 payout address                                                        |
| `--l1-datum <cbor>`           | Plutus data CBOR for the payout                                              |
| `--refund-address <address>`  | where a refused withdrawal's ADA returns; default `--l1-address`             |
| `--refund-datum <cbor>`       | Plutus data CBOR for the refund                                              |
| `--lovelace <n>`              | order lovelace; quoted if omitted                                            |
| `--node-endpoint <url>`       | a Midgard node's public HTTP API serving this deployment                     |

On the first run the tool checks, through the node, that:

- the node serves the same deployment as the manifest;
- the output is unspent;
- the transaction that produced it is committed;
- the output belongs to the signing wallet's payment key;
- every non-ADA policy in the output resolves to an L1 policy preimage via `GET /bridged-policies` (verified client-side) or `--l1-policy <hex>`, translating derived L2 bridged policies back to real L1 policies in `WithdrawalBody.l2_value` and refusing unbridged L2-native tokens upfront.

It then records the output's translated L1 value. A rerun uses the recorded value and does
not contact the node.

`--all` and `--select-lovelace` list the outputs at the wallet's address through the node, keep
those whose producing transaction is committed and whose assets are withdrawable (skipping UTxOs
carrying unbridged L2-native tokens), and `--all` withdraws them one at a
time in out-ref order, each under the submission id `ID/TXHASH#INDEX`. It prints one outcome per withdrawal. If it stops (a refusal
or exit 75), rerun it with the same `--submission-id`: withdrawals already
recorded resume instead of signing again.

## Operator rehearsal commands

`forced-order` and `plutus-tx` produce the forced orders and Plutus L2
transactions the Preprod rehearsal journey needs
([public_testnet_readiness.md](../../docs/public_testnet_readiness.md),
"Journey"). They spend the wallet's own L2 outputs, which the node at
`--node-endpoint` must serve (deposit to the wallet's L2 address first). They
keep no record: a rerun builds and submits a new transaction.

```sh
midgard-user forced-order --shape SHAPE --node-endpoint URL \
                          --manifest PATH --l1 kupmios --kupo-url URL --ogmios-url URL \
                          --wallet-seed-phrase-file PATH [--json]
midgard-user plutus-tx    --node-endpoint URL --manifest PATH \
                          --wallet-seed-phrase-file PATH [--json]
```

Both refuse a node that serves a different deployment from the manifest.

`forced-order` builds one L2 transaction of the named shape, checks it with
`screenMidgardForcedTxAdmission` (the same checks as the tx-order mint),
mints a forced order carrying it on L1 and waits until the order is on chain.
It prints the L2 transaction id, the forced bytes, the order's L1 hash, its
event id and the time by which a block must include it. A refused shape stops
at the screen: the command exits 1 naming the check, and nothing is
submitted.

| `--shape`                 | The L2 transaction                      | The mint                                 |
| ------------------------- | --------------------------------------- | ---------------------------------------- |
| `plain`                   | one spend input, outputs without data   | admits                                   |
| `inline-datum`            | an output with an inline datum          | admits                                   |
| `native-mint`             | a mint under the wallet's native policy | admits                                   |
| `reference-input`         | a reference input (needs 2 L2 outputs)  | admits                                   |
| `required-signer`         | the wallet's key as a required signer   | admits                                   |
| `validity-upper-bound`    | an L2 validity upper bound              | refuses at `has_no_validity_upper_bound` |
| `plutus-mint`             | a PlutusV3 mint (it has a redeemer)     | refuses at `has_no_redeemers`            |
| `reference-script-output` | an output with a reference script       | refuses at `outputs_are_admissible`      |

The mint's other refusals (no spend input, auxiliary data, observers on an
untagged network, an oversized output value, the fixed item prefixes and the
mint order) need bytes lucid-midgard never builds, so no shape produces them.
Kupo must index the wallet, the tx-order address and the hub oracle address.

`plutus-tx` mints one token under an always-succeeds PlutusV3 policy, has the
node evaluate it, submits it and waits for the node's verdict. It exits 0 on
`accepted` or `committed` and 1 on `rejected`, printing the node's code.

## Indexer requirements

Kupo must index every address the submission reads or creates outputs at.
That means the wallet's address and the deployment's deposit or withdrawal
list address. Otherwise the wallet's coins or the transaction's status look
missing. Before signing anything, the tool asks Kupo (`GET /patterns/{address}`)
whether each address is covered, and refuses by name if one is not.

Run Kupo with `--match "*"`, or with patterns that cover both addresses, and
without `--prune-utxo`.

## Exit codes

| Code | Meaning                                                                      |
| ---- | ---------------------------------------------------------------------------- |
| 0    | confirmed (or `status` and `--help` succeeded)                               |
| 75   | pending: a transaction may still land; rerun with the same `--submission-id` |
| 1    | refused: bad input, a conflicting request, or an unusable manifest/indexer   |

## The record

```
<record-dir>/<hubOraclePolicyId>/<sha256("Deposit:" | "Withdrawal:" + id)>/   mode 0700
  intent.json         the request and its intent hash; written once
  attempt-0001.json   one signed transaction, its hash and TTL slot; written once
  attempt-0002.json   ...
```

Every file is created once, with mode `0600`, using a no-replace atomic write.
Nothing in the record is ever rewritten or deleted.

A rerun whose request differs from `intent.json` is refused: use a new
`--submission-id` for a new request. Each attempt file is checked when it is
read, and a file that does not check is refused by name.
