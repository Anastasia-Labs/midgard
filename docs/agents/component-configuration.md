# Component configuration and wallet storage

Each executable service reads `config.yaml` in its working directory. Use
`MIDGARD_CONFIG_FILE=/absolute/path/config.yaml` for service managers, containers
or an alternate configuration location. An explicitly selected missing file is a startup error.
An absent default file leaves environment-only launches available.

The YAML is a flat mapping of existing configuration names to nonempty strings.
Explicit process environment values take precedence over YAML; for the sequencer,
YAML takes precedence over `.env`. Quote numbers and booleans. Duplicate keys,
aliases, nested values and invalid YAML fail before applying any settings.
Parser errors omit the file contents. Component validators still validate the
resulting settings and wallet identities.

Set `MIDGARD_CONFIG_MODE=disabled` to prevent YAML loading.
`MIDGARD_DOTENV_MODE=disabled` also skips the default `config.yaml`, but not a
file named by `MIDGARD_CONFIG_FILE`. Set these in the environment, not in the
YAML.

| Component                 | Local credential file                | Wallet roles                                                     |
| ------------------------- | ------------------------------------ | ---------------------------------------------------------------- |
| Sequencer and its tools   | `demo/mg-sequencer/config.yaml`      | Operator, merge, reference publisher, user                       |
| DA committee members      | `demo/da-committee-node/config.yaml` | Indexed committee signers, L1 submission, availability responder |
| Fault-proof watcher       | `demo/mg-challenger/config.yaml`     | Prover and availability challenger                               |
| Public retained DA reader | Its own directory's `config.yaml`    | No wallet; dedicated libp2p identity                             |

Runtime genesis is empty on every network, so L2 wallets are funded only by deposits.
The `TESTNET_GENESIS_WALLET_*` seeds create no balances.

Templates are in each package as `config.example.yaml`; the public reader has
`public-retained-da.config.example.yaml`. The sequencer and the DA committee also
have `config.preprod-public.example.yaml`, listing every setting the
preprod-public profile requires; the watcher's `watcher-process.example.json`
already has the preprod-public shape. Copy a template to the private path,
remove the empty `{}` mapping when adding settings, and use mode `0600`.
Private `demo/**/config.yaml` files and `.env.bak-*` backups are git-ignored.
Do not put real credentials in examples, tracked files, command arguments or
logs; nothing scans for them.

`midgard-node-tools` uses the sequencer's loader: launch from `demo/mg-sequencer` or
select its file explicitly. Committee signer mnemonic sources use
`cardano-seed:`, committee L1 submitter sources use `seed:`, and watcher wallet
environment sources contain the raw mnemonic. These prefixes are not interchangeable.
Each DA process selects one indexed source with `DA_SIGNER_INDEX`; an explicit
process value overrides the file's default. For example, from the DA package,
`DA_SIGNER_INDEX=1 node dist/index.js` selects member 1 from the shared file.
Do not mix indexed sources with the single-process `DA_SIGNER_KEY_SOURCE` form.
Missing selected sources fail startup; membership is still validated against
the deployment. Sharing the file does not start multiple members or supply their
individual transport/database configuration.

The watcher's `--config watcher-process.json` still describes protocol, storage
and authority configuration. Its wallet `keySource` entries must use environment
references to the variable names populated from YAML. File references
read their named files. Library config parsers read no local file
implicitly; the executable entrypoints load YAML.

Docker does not automatically mount host YAML files. A service deployment must
mount its private file read-only and set `MIDGARD_CONFIG_FILE` to the container
path. The watcher's Compose file mounts one key file per wallet; changing it to
YAML also needs matching environment references in its process JSON.
