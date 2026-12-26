# Midgard canonical consensus profile V1

Status: normative implementation contract for the next validator deployment.
This is the sole pre-launch Midgard profile. Release activation remains closed
until the validator-hash-bound proof evidence is complete.

## 1. Safety rule

A transaction feature is supported by V1 only when an honest challenger can
make an incorrect operator verdict or state transition lose on L1 before the
challenged block matures. Off-chain admission, committee checks, and honest-node
agreement are defence in depth; none of them substitutes for the L1 path.

Unknown versions, unknown machine instructions, missing preimages, malformed
proofs, unavailable bisection nodes, non-canonical encodings, and witnesses
that exceed a compiled proof bound fail closed.

## 2. Exact version tuple

The canonical deployment uses one indivisible version tuple:

| Surface                             |                         V1 value |
| ----------------------------------- | -------------------------------: |
| consensus profile id                |           `midgard-consensus-v1` |
| `Header.protocol_version`           |                              `1` |
| native transaction version          |                              `1` |
| transition-step schema              |                              `1` |
| validation-machine version          |                              `1` |
| validation-trace descriptor version |                              `1` |
| validation-dispute version          |                              `1` |
| DA inner payload schema             |                              `1` |
| CEK constant-value schema           |                              `1` |
| proof submission envelope           |                              `1` |
| deployment manifest schema          | `midgard-deployment-manifest-v1` |
| protocol-info API                   |                              `1` |

No component may negotiate individual members of the tuple. A deployment
either matches the complete tuple and profile digest or refuses to start,
submit, build, sign, attest, or challenge. Any non-V1 tuple is rejected.

## 3. Authenticated block data

### Manifest and retained bytes

The producer seals a committee block with the canonical CBOR manifest
`[1, deployment_fingerprint, header, [[blob_id, byte_length], ...]]`.
The fingerprint is 28 bytes. The header is a byte string containing canonical
header CBOR. Its Blake2b-224 digest is the header hash. A manifest fits one
64 KiB message and lists 1 to 256 distinct blob IDs in order. Each ID is the
SHA-256 of the exact encoded blob, whose byte length must match the reference.
The concatenation of those blobs in manifest order is the DA payload. The
manifest and any earlier blob offers are outside that byte string.

Each blob is one self-delimiting CBOR envelope
`[1, encoding, inner_length, inner_sha256, body]`. Identity (0) and zstd (1)
both require the recovered bytes to match the declared length and SHA-256.
The encoded blob and its decoded entry list each fit 1 MiB. The aggregate
limit `maxDaPayloadBytes` applies to the concatenated encoded blobs. The
[entry codec](../demo/midgard-core/src/da-blob.entries.ts) defines the inner
schema as a definite-length canonical CBOR array. Each entry is an array
with an unsigned tag followed by byte strings.

| Entry                 | Fields in wire order          | Leaf used for the counted root                                                           |
| --------------------- | ----------------------------- | ---------------------------------------------------------------------------------------- |
| Normal transaction    | `[0, tx]`                     | Derive the transaction ID and compact source from the canonical full transaction (§4).   |
| Withdrawal            | `[1, key, value]`             | L1 output reference and withdrawal value                                                 |
| Deposit               | `[2, key, value]`             | L1 output reference and deposit value                                                    |
| Forced transaction    | `[3, key, value, submission]` | Order output reference and `ForcedInclusionTxV1`, bound to the canonical submission (§4) |
| Transition step       | `[4, key, value]`             | Step index and V1 transition step                                                        |
| Event-to-step mapping | `[5, key, value]`             | Event key and event-to-step value                                                        |

The sequencer places each transition step immediately before its corresponding
event-to-step entry so zstd can reuse the event identifier. These remain
separate entries. The sequencer can offer complete transaction and trace blobs
before seal. It reuses only whole blobs consistent with the final block and
cuts the remaining entries at seal. Packing and arrival order do not affect
the six roots. Changing the retained bytes changes the availability commitment
even when the roots stay the same.

### Committee admission and L1 verification

A member checks each [blob](../demo/da-committee-node/src/da/blob-check.ts)
and the [complete block](../demo/da-committee-node/src/da/block-check.ts).
It checks normal transactions against the profile, binds each forced source
to its submission, enforces the aggregate transaction-byte and ledger-operation
limits, and checks canonical keys, steps and mappings. Step keys must equal
the encoded step indexes. For `n` steps these are the integers in `[0, n)`,
each appearing once. A nonempty root binds its domain, trie root and actual
leaf count. An empty trie has the empty Merkle root. The member rejects
duplicate keys within a root, including across blobs, and requires all six
roots to match the header. It takes `utxos_root` from the header.
A challenger reconstructs the predecessor ledger by replay.

The member builds [`CommitmentV1`](../demo/midgard-core/src/da-commitment.build.ts)
over the retained payload using the hub oracle policy ID, header hash and
deployment response geometry. Chunks and tranches can cross blob boundaries.
The member signs `attestation_message_v1(commitment)` and publishes its
signature only after the block and signature are durable. The queue node stores
`commitment_hash_v1(commitment)`. The [committee verifier](../onchain/plutarch/src/Midgard/Validators/DaVerifier.hs)
checks the commitment, governed signature threshold and bonded pool at commit.

The [L1 header rule](../onchain/plutarch/src/Midgard/Validators/StateQueueYields/Commit.hs) enforces
the protocol version, per-source count bounds, the sum of the event counts,
and equality of the step and event counts. It requires an empty
`validation_traces_root` and zero `validation_trace_count`. Transition-trace
fault proofs cover discrepancies between committed counts and members,
source coverage, duplicate trace events, phase agreement and the two directions
of the event-to-step mapping.

### Validation disputes

Blobs carry no validation-trace descriptors or validation-machine witnesses.
A normal transaction's committed verdict is acceptance. A forced transaction's
verdict is part of its forced-inclusion leaf. In an interactive dispute (§7)
the challenger supplies a trace root and step count, and each defender
commits its own root over that step count. Each tree covers state hashes at
indices zero through `step_count` and repeats its final leaf to the next power
of two. L1 checks openings only in that index range.

## 4. Canonical transaction and forced-order data

Native transaction V1 is the canonical off-chain/DA encoding. It treats each
dynamic field preimage as an independently bounded proof item instead of
requiring the complete transaction in one fault-proof transaction.

```text
MidgardTransaction {
  version = 1,
  validity,
  body,
  witness_set,
}

MidgardTransactionWitnessSet {
  addr_tx_wits,
  script_tx_wits,
  redeemer_tx_wits,
}
```

Each field preimage uses the canonical definite-array/byte-envelope grammar in
[MidgardTx §5](spec/midgard-tx.md#5-the-uniform-enveloped-preimage-grammar).
Nested datum/redeemer Plutus Data follows §6.2, including its required
indefinite list and long-byte-string forms.
The compact transaction commits each field hash and the full witness-set hash.
The transaction id remains the domain-separated hash of the canonical compact
body and version.

A V1 transaction-root value is the exact Plutus-Data projection produced by the
production native encoder:

```text
L2TransactionSourceV1 {
  tx_id,
  source: NativeTxProofSourceV1 {
    compact_cbor,
    witness_set_compact_cbor,
    field_preimage_lengths_cbor,
  },
}
```

The map key is the 32-byte `tx_id`, and duplicate keys are rejected. A
V1 transaction-order payload commits a distinct validity-free forced source
and its forced-domain proof commitment. The operator adds a typed verdict in the forced-inclusion leaf.
The forced-transactions source root maps
the serialized L1 order output reference (not the L2 transaction ID) to:

```text
ForcedInclusionTxV1 {
  tx_id,
  submitted_source: ForcedTxProofSourceV1 {
    compact_cbor,
    witness_set_compact_cbor,
    field_preimage_lengths_cbor,
  },
  verdict: ForcedTxValid | ForcedTxInvalid { reason: RejectionReasonV1 },
}
```

The submitted full encoding is `[1, body, witness_set]`, and its compact has
`[1, compact_body, witness_set_hash]`. Neither contains validity. The verdict
is the only operator decision; changing it preserves the original source and
body-derived ID. The forced commitment uses `MidgardForcedTxProofSourceV1`.
Normal transactions retain their four-element encoding and native hash domain.
Forced ledger size is submitted byte length plus one; transport uses actual bytes.

The hashed profile requires
`forcedTransactionSourceEncoding: "midgard-forced-submission-v1"`.
The source encoding is part of deployment identity: profile, validator, DA and
journal identities built under another encoding cannot attach to this
deployment. Validators and dependent identities must be
regenerated together. Existing persistent deployments are not reset or migrated
implicitly; a fresh deployment requires its own explicit lifecycle decision.

The same L2 transaction may therefore occur under multiple order keys, and
each forced value preserves the exact operator verdict constructor. The
normal map is committed under `TransactionsV1RootDomain`; the forced map is
committed under `ForcedTransactionsV1RootDomain`. These domains are distinct
and are part of the counted-root preimage.
The canonical input and generated TypeScript/Plutarch golden are maintained at
`demo/mg-sequencer/tests/fixtures/transaction-root-v1.canonical.json`; run
`pnpm --dir demo run fixtures:transaction-root-v1:check` to verify that the
derived JSON and Plutarch projection are fresh.

Normal DA carries every canonical field preimage. Forced-order material follows
[MidgardTx §8.11](spec/midgard-tx.md#811-forced-order-material-carriage-normative):
the order mint authenticates each non-empty field through the shared field-access
door, using inline, raw-UTxO, or certified carriage. The ordered carriage vector
must be exhausted exactly; empty fields have the canonical one-byte encoding.
Authenticated lengths must match the compact source's declared lengths.

The order datum commits the transaction source, not carriage output references.
After minting, material is available from L1 history and addressed by digest;
order settlement does not consume the carriage UTxOs. Raw material remains in
the publisher's custody and can be reclaimed after minting. A later dispute
re-publishes identical bytes when needed. The burn carries an empty material
vector. The implementation is in
[`TxOrder.hs`](../onchain/plutarch/src/Midgard/Validators/UserEvents/TxOrder.hs).

The variable-width field walk still has the execution-budget limitation documented in §8.11;
release acceptance must resolve that limitation for the required capability floor.

## 5. Validation machine

`ValidationMachineV1` is deterministic and total over canonical bounded
inputs. It has these ordered phases:

1. field-by-field canonical decode, size, version, and domain checks;
2. transaction-id, compact, and field-preimage-hash binding;
3. static network, fee, and immutable-body rules;
4. spend/reference-input uniqueness, disjointness, and validity-bound shape;
5. required-signer and address-witness verification;
6. stateless Phase-A native-script validation;
7. stateless observer and script-bundle preconditions;
8. validity-at-slot and prior-state spend/reference resolution with MPF
   membership/non-membership witnesses, including input authorization;
9. script-source, reference-script, redeemer-purpose, protected-receive, mint,
   and observer discovery;
10. resolved native-script evaluation;
11. exact script-language-set and script-integrity binding;
12. PlutusV3/MidgardV1 context construction and CEK execution for spend, mint,
    receive/protected-output, and observe purposes;
13. multi-asset input/output/mint/fee accounting;
14. absorbing acceptance or rejection (`Terminal`).

The phase code order above is consensus data. The sole pre-launch machine
version is `1`; it includes authenticated source constants, a distinct
runtime-only script-context term, and work-witness hashing using Plutus Data's exact
`serialiseData` byte-string chunking. See
[`consensus-profile.ts`](../demo/midgard-core/src/consensus-profile.ts).

Every state commits the phase, program counter, immutable transaction/source
commitment, prior ledger root, work-stack roots, accumulated execution units,
and current verdict. A terminal state is absorbing, which makes Merkle padding
unambiguous.

The machine state carries no ledger delta commitment. An accepting execution
moves from multi-asset accounting directly to `Terminal`, whose acceptance work
witness is the fixed `[1, h'']`.

The same initial-state constructor and machine apply to normal and forced
transactions. Source authentication differs; transaction semantics do not.

## 6. Script programs and CEK

Script witnesses and reference scripts carry their Cardano bytes and are
identified by `H = blake2b_224(language ‖ bytes)`. A dispute takes a script's
term graph from the permissionless script-decode record for `H`
([`ScriptDecode.hs`](../onchain/plutarch/src/Midgard/Validators/ScriptDecode.hs)),
which holds `Decoded` (term root and program version) or `Refused` (class and
bit offset).

The decoder reads the raw Flat exactly as the Cardano ledger reads a
Plutus V3 script at protocol version 11: it refuses every program Cardano
refuses and accepts every spelling Cardano accepts, such as padded Flat words
and non-minimal Data constant encodings. The graph commits each constant's
value in canonical form, so every spelling of a program builds the same graph.
UPLC 1.1.0 type-instantiation forces that the authoring
library represents implicitly around polymorphic builtins are restored as
explicit authenticated term nodes. Missing, duplicated, or otherwise
non-canonical builtin forces therefore reject instead of being normalized into
a different proof program.

Term, environment, value, and continuation nodes are domain-separated and
hash-addressed. A CEK one-step witness supplies only the preimages touched by
that transition. L1 checks every supplied node hash and computes the unique
next state. Builtin execution uses the corresponding Plutus V3 builtin with
the exact Plutus V3 cost-model digest. Unknown term tags, builtin tags, language
versions, or cost-model digests are rejecting terminal states.

PlutusV3 receives the canonical Cardano-compatible Plutus V3 context defined by the
technical specification. MidgardV1 receives the protected-address/receive and
observer-aware context. Receiving is not accepted for PlutusV3. Script success
means a halting CEK constant within the redeemer's declared and profile
execution-unit bounds; error, non-constant halt, or budget exhaustion rejects.

## 7. Interactive dispute

A challenger opens a case against one event of a committed block. The header
commits no validation-trace descriptor, so the opener authenticates the
event's transition step, its event-to-step member and its transaction source
under the challenged header, and derives the initial machine state from them
([`Midgard.FaultProof.ValidationTrace.Claim`](../onchain/plutarch/src/Midgard/FaultProof/ValidationTrace/Claim.hs)). Only a normal transaction with a non-empty
redeemer field opens a case; a forced source is refused. The challenger
commits a trace root and a step count, proves a Terminal Rejected state at leaf
`step_count` of that root, and posts a bond.

Each active operator may defend a case once, with its own trace root over the
same step count and a state at the last step that is not a Terminal state with
a verdict other than Accepted. Each defense starts one thread between the
challenger and that defender:

1. defender and challenger bisect the interval, each revealing its midpoint
   under its own trace root;
2. each move is bound to the current interval and trace roots;
3. the interval shrinks until it contains one machine transition;
4. the L1 one-step verifier computes the successor from the agreed pre-state
   and checks the challenger's claimed successor against it.

Each side has a cumulative move clock, and the side to move loses its thread
once its remaining clock has passed. Timeout branches are explicit validator
transitions, not watcher policy. A reveal is proven under the revealing side's
trace root, so any party may submit it. A thread closes into its case as a
challenger win, when the defender's turn timed out or the one-step verifier
certified the challenger's step, or as a defender win, when one of the
challenger's turns timed out ([`Midgard.FaultProof.ValidationTrace.Case`](../onchain/plutarch/src/Midgard/FaultProof/ValidationTrace/Case.hs)). A challenger whose
step does not verify cannot close the thread and loses it on its clock. The
case closes once no thread is open and either a
defender has won or the defense window has passed; a case with a thread still
open closes after D_case, and the block then stands. The case mints a
fraud-proof result only when no operator defended or the challenger won every
thread, and the challenger's bond is then refunded. Otherwise the block stands
and the bond is forfeited.

Dispute version 1 allows at most 32 bisection rounds. A case opens by the
challenged block's commit time (its state-queue `block_time`) plus half
maturity (`case_can_open`), and lasts at
most D_case = 2 C + 2 (2 rounds + 3) L_d + R, from the profile's side clock C,
dispute validity range L_d and resolution allowance R
([`Midgard.FaultProof.ValidationTrace.Core`](../onchain/plutarch/src/Midgard/FaultProof/ValidationTrace/Core.hs)): `210,480,000` ms on public timing. Public block
maturity is seven days (`604,800,000` ms). A profile that installs the
execution dispute needs maturity of at least 2 D_case + 1
(`minValidationDisputeMaturityMs`, `420,960,001` ms on public timing); one that
excludes it is not held to this floor. A differently versioned response
schedule or non-exact maturity fails manifest admission.

For a forced order, a terminal verdict different from the operator verdict is
a fault. Therefore a valid transaction classified invalid/no-op and an invalid
transaction classified valid/effectful are both challengeable. An invalid
forced transaction whose no-op transition matches its rejecting terminal
state remains supported. The interactive dispute refuses forced sources, so
it is not the route for these faults.

## 8. Transition binding

An accepting terminal state derives the exact ordered delete/insert ledger
operations. The transition-trace one-step proof checks those operations
against the prior root. A rejecting terminal state derives no operations and
requires `pre_utxos_root == post_utxos_root`.

The rejecting terminal's no-op obligation is discharged **at this
transition-binding layer only**, and never by mutating a validation-machine
state field. Concretely it is enforced two ways: the rejection work witness
itself commits `post root = prior root` with an empty operation list
(`encode_terminal_rejection_witness`); and any actual ledger movement on a
forced transaction committed as `ForcedTxInvalid` is a unilateral fault
(`onchain/plutarch/src/Midgard/FaultProof/TransitionTrace/Proof.hs`).

V1 requires the same accepted-transaction transition witness for valid forced
transactions as for normal L2 transactions, with forced-source membership and
full-transaction binding. The committee retains the complete forced submission.
Block construction and replay apply the validated delete/insert frontier.
Release activation remains closed until the complete validator-hash-bound
normal and forced proof paths satisfy the release-evidence gate.

## 9. Feature surface

After the L1 verifier and dispute game are deployed, V1 supports:

- mint and burn, including mint-policy authorization;
- spend and reference inputs;
- inline and reference native/PlutusV3/MidgardV1 scripts;
- script payment credentials and redeemers;
- protected public-key and script outputs, including receive purposes;
- required observers;
- valid effectful forced transactions;
- invalid forced transactions as proved no-ops.

Builders retain mint/burn and script APIs. Support is selected by the exact
connected V1 deployment tuple, never by an operator boolean.

## 10. Compiled bounds and proof-fit gate

No 8 KiB aggregate transaction ceiling exists in V1. The effective transaction
bound is derived by summing every bounded dynamic field in the canonical
encoding and then adding its fixed-size fields and CBOR framing.

[Appendix A](#appendix-a--exact-compiled-profile) is the generated inventory of
profile limits. Do not maintain a second prose table of those values. The limits
are defined in
[`consensus-profile.ts`](../demo/midgard-core/src/consensus-profile.ts); field
carriage is defined by [MidgardTx §8](spec/midgard-tx.md#8-field-preimage-carriage-three-tiers).
The profile's transaction-field chunk reservation and CEK blob chunk limit are
not the field-carriage chunk size `K`.

The pooled DA committee bond adds no field to this profile. Its
economics and timing are deployment-profile and availability `ParametersV1`
values: the DA bond, the slash penalty, the pool floor, the minimum top-up, the
challenge record lovelace, the maximum timeout fee, the challenge window, the
slash grace and the withdrawal delay. The
[economics decision record](midgard/decisions/0002-canonical-v1-goal-economics-and-margins.md)
(§2.6) owns the pool amounts and timing; the maximum timeout fee stays a
deploy-time value of the manifest's `availabilityChallenge` section. They bind a
deployment through its validator hashes, deployment profile digest and
manifest, so changing one is a redeploy, but Appendix A and its digest do not
move.

Aggregate fields and full ledger-output preimages can exceed one proof
transaction's available witness budget. Their bounds therefore require
incremental authentication and consumption, with real transaction framing
included in each step's measurement. Plutus scripts are carried as their
Cardano bytes. The aggregate DA size includes the complete encoded blob
envelopes in manifest order.

Measured bytes and execution units are evidence tied to a compiler, blueprint,
parameters, and fixture; they are not additional consensus constants. Use the
[component-spec carriage measurements](spec/midgard-tx.md#810-cost-claims--the-carriage-measurements)
and [fault-proof testing status](fault-proofs/testing-status.md) to locate
measurement commands and limitations. Unsigned CML framing estimates do not
activate the current profile.
Release evidence must measure the actual applied publication, resolution, and
settlement transactions against the deployment's Cardano parameter snapshot.

These are upper bounds, not throughput targets. A release may lower a bound
without changing semantics only by deploying a distinct profile id and
digest. It must never raise one in place.

Before V1 is marked supported, generated worst-case witnesses for every
machine instruction and builtin must satisfy all of:

- serialized L1 proof transaction at or below the deployment's measured
  `maxTxSize`;
- execution memory and CPU at or below the deployment's measured protocol
  limits with a 20% reserve;
- challenger can complete 32 rounds plus settlement inside half the maturity
  window under the configured response deadlines — the maturity window for
  this threshold is the exact V1 production block maturity (seven days;
  half-maturity 302,400,000 ms), never a scaled acceptance or test window
  (owner clarification, 2026-08-06);
- the encoded DA payload, each blob and each decoded entry list stay within
  their respective limits
- mutation tests show unknown tags, omitted nodes, oversized preimages, wrong
  roots, and timeout paths all reject.

If any instruction has no fitting witness, that instruction and every script
language version that can reach it remain unsupported in a different profile.
V1 must not advertise partial builtin coverage as PlutusV3 or MidgardV1
support.

## 11. Release evidence

The support claim requires:

- Plutarch positive/negative tests for every machine instruction and terminal
  rule;
- differential traces against the off-chain evaluator for all UPLC terms and
  Plutus V3 builtin tags supported by the version;
- adversarial disputes for wrong endpoints, wrong midpoint, wrong CEK step,
  withheld response, and both forced-verdict directions;
- property tests for value conservation, mint/burn, source resolution,
  redeemer cardinality, and protected/observer purposes;
- end-to-end normal and forced transactions for native, PlutusV3, and
  MidgardV1 scripts;
- generated proof-size/CPU/memory and DA-bound reports tied to the validator
  hashes and deployment profile digest.

No documentation or API may report a V1 feature as supported before all of
that evidence is present for the deployed validator hashes.

## Appendix A — Exact compiled profile

This block is generated from the compiled canonical profile of the checkout's
selected deployment (`preprod-testing`), so its maturity and
`coinsPerUtxoByte` values are that profile's. CI checks it
byte-for-byte so documented limits, features, schema identities, proof
families, and the profile digest cannot drift from source.

<!-- BEGIN MIDGARD_CONSENSUS_PROFILE_V1_GENERATED: do not edit -->

Profile digest: `83de3ac2c03140e5eaa06a81afa7b1ae40ca2dd26710fa3b09e6aaf3d1e5610c`

```json
{
  "cekValueSchemaVersion": 1,
  "daEnvelopeVersion": 1,
  "daPayloadVersion": 1,
  "daRuntimeManifestSchemaVersion": "midgard-da-libp2p-runtime-manifest-v1",
  "daTransportProtocolVersion": 1,
  "deploymentManifestSchemaVersion": "midgard-deployment-manifest-v1",
  "features": [
    "mint_burn",
    "reference_inputs",
    "native_cardano_scripts",
    "plutus_v3_scripts",
    "midgard_v1_scripts",
    "script_witnesses",
    "redeemers",
    "reference_scripts",
    "script_payment_credentials",
    "protected_outputs",
    "required_observers",
    "valid_forced_transactions",
    "invalid_forced_transactions"
  ],
  "forcedTransactionJournalVersion": 1,
  "forcedTransactionSourceEncoding": "midgard-forced-submission-v1",
  "headerSchemaVersion": 1,
  "ledgerOutputSchemaVersion": 1,
  "limits": {
    "blockMaturityMs": 900000,
    "coinsPerUtxoByte": 4310,
    "maxAddressWitnessCount": 16384,
    "maxAddressWitnessesPreimageBytes": 32768,
    "maxCanonicalTransactionBytesPerBlock": 134217728,
    "maxCekBlobChunkBytes": 4095,
    "maxCekBuiltinTag": 100,
    "maxCekDirectBlsExpressionDepth": 20,
    "maxCekDirectBlsMillerLoopLeaves": 20,
    "maxDaPayloadBytes": 67108864,
    "maxDepositCount": 10000,
    "maxDistinctAssetCount": 16384,
    "maxForcedTransactionCount": 10000,
    "maxL2TransactionCount": 150000,
    "maxLedgerMembershipProofOverheadBytes": 12288,
    "maxLedgerOperationCount": 600000,
    "maxLedgerOutputPreimageBytes": 16384,
    "maxMintPreimageBytes": 32768,
    "maxNativeScriptDepth": 16384,
    "maxNativeScriptNodeCount": 16384,
    "maxOutputCount": 16384,
    "maxOutputsPreimageBytes": 32768,
    "maxOutputValueCborBytes": 5000,
    "maxRedeemersPreimageBytes": 32768,
    "maxReferenceInputCount": 16384,
    "maxReferenceInputsPreimageBytes": 32768,
    "maxRequiredObserverCount": 16384,
    "maxRequiredObserversPreimageBytes": 32768,
    "maxRequiredSignerCount": 16384,
    "maxRequiredSignersPreimageBytes": 32768,
    "maxScriptExecutionCount": 16384,
    "maxScriptWitnessesPreimageBytes": 32768,
    "maxSinglePublicationCompleteItemBytes": 14396,
    "maxSpendInputCount": 16384,
    "maxSpendInputsPreimageBytes": 32768,
    "maxTotalEventCount": 180000,
    "maxTransactionAggregateFieldBytes": 32768,
    "maxTransactionFieldChunkBytes": 4095,
    "maxTransactionFieldProofOverheadBytes": 7168,
    "maxTransitionStepCount": 180000,
    "maxTxCanonicalCborBytes": 295041,
    "maxValidationBisectionRounds": 32,
    "maxValidationMachineStepCount": 4294967295,
    "maxValidationTraceCount": 160000,
    "maxWithdrawalCount": 10000,
    "minSupportedL1MaxTxBytes": 16384,
    "minSupportedL1MaxTxCpuUnits": 10000000000,
    "minSupportedL1MaxTxMemoryUnits": 16500000,
    "minSupportedTransactionExecutionCpuUnits": 10000000000,
    "minSupportedTransactionExecutionMemoryUnits": 16500000,
    "minValidationDisputeMaturityMs": 21560001
  },
  "mpfProofSchemaVersion": 2,
  "nativeTransactionProofSourceVersion": 1,
  "nativeTransactionVersion": 1,
  "profileId": "midgard-consensus-v1",
  "proofSubmissionEnvelopeVersion": 1,
  "protocolInfoApiVersion": 1,
  "protocolVersion": 1,
  "requiredProofFamilies": [
    "validation-trace-endpoint",
    "validation-trace-bisection",
    "validation-machine-one-step",
    "validation-dispute-timeout",
    "transition-trace-accepted-transaction",
    "transition-trace-rejected-no-op",
    "forced-transaction-verdict-mismatch"
  ],
  "scriptProofSchemaVersion": 1,
  "stateQueueSchemaVersion": 1,
  "transactionFieldPublicationSchemaVersion": 1,
  "transactionOrderSchemaVersion": 1,
  "transitionStepSchemaVersion": 1,
  "validationDisputeVersion": 1,
  "validationMachineVersion": 1,
  "validationTraceDescriptorVersion": 1
}
```

<!-- END MIDGARD_CONSENSUS_PROFILE_V1_GENERATED -->

`requiredProofFamilies` names release obligations, not a coverage attestation.
Use the [coverage matrix](fault-proofs/coverage-matrix.md) and
[public-testnet checklist](public_testnet_readiness.md) to assess completion for
a particular revision and deployment.
