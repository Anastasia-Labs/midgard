# Facts one validator may take from another

A validator drops a check only when something else already guarantees the fact
(see the rules in [PORT-STATE.md](../PORT-STATE.md)). Ledger guarantees are in
[ledger-invariants.md](ledger-invariants.md). This file holds the other two
kinds (originally recorded against the Aiken reference commit `8f89d0d04` and
maintained for the Plutarch validators in `onchain/plutarch/src/`):

- **S: state-token invariants.** A token that is minted once and whose UTxO
  can only be spent under a validator that re-creates it keeps whatever that
  validator enforces on every write. A reader that authenticates the token
  takes those facts without checking them again.
- **C: co-execution.** Two scripts that cannot run apart in a transaction
  shape; a fact one of them checks is not checked by the other.

Cite a fact at the site of the dropped check by its id: `-- S1: ...`.
Historical Aiken file/line proofs below reference the pre-port snapshot
`8f89d0d04`; each invariant is preserved by the corresponding Plutarch module
under `onchain/plutarch/src/Midgard/`.

## S1: the DA params NFT

Token: `(da_params_governor script hash, "MIDGARD_DA_PARAMS")`.

**Fact.** In every UTxO set, at most one UTxO holds this token; it holds
exactly one; its payment credential is the governor script; it has no
reference script; its datum is inline and is a `DaParamsDatum` (constructor
0, exactly five fields of the declared kinds) that passes `valid_datum`.

**Proof.** `validators/da-params-governor.ak`:

- Supply. The mint handler accepts only a mint of exactly one token of this
  name (513-518) in a transaction that spends `init_ref` (520). An output
  reference is spent at most once, so the handler succeeds at most once, and
  it has no burn arm (a negative quantity fails 518).
- First write. The one output holding the token (`only_output_with_nft`,
  134-160) passes `valid_params_output` (162-178: inline datum, no reference
  script, full cast at 175, `valid_datum` at 176) and sits at
  `Script(policy)` (525-526).
- Every later write. The token's UTxO is at the governor script, so spending
  it runs the spend handler. It requires the spent input to hold the token
  (548-549), finds the one output holding it (558), requires
  `valid_params_output` of it again (560-562) and the same address (563).
- No other path. A UTxO at the script without the token cannot be spent (549),
  and nothing else can move the token.

**Dropped on this fact.**

| Reader | Aiken check | Where |
| ------ | ----------- | ----- |
| `get_da_params`, used by `da_verifier.committee` and by `da_bond_pool` (Begin, Cancel, Complete) | reference input has no reference script | `lib/midgard/da-params.ak:69` |
| same | payment credential is `Script(da_params_policy_id)` | `lib/midgard/da-params.ak:75-76` |
| same | full cast of the datum (`expect datum: DaParamsDatum`) | `lib/midgard/da-params.ak:80` |
| `da_params_governor.spend` (`DaParamsGovernor.hs`) | spent params input has no reference script (`pnoReferenceScript inputReferenceScript`) | `validators/da-params-governor.ak:545` |

Kept: the token quantity (78-79), which is what authenticates the UTxO, and
the fields each reader uses.

The readers' `da_params_policy_id` parameter must be the governor's script
hash; that is deployment parameterization, which is trusted.

## S2: the DA bond pool NFT

Token: `(da_bond_pool script hash, "MIDGARD_DA_BOND_POOL")`.

**Fact.** At most one UTxO holds this token; it holds exactly one; its address
is `Script(pool)` with no stake credential; it has no reference script; its
value is lovelace and the token only; its datum is inline and is exactly
`Bonded` (`Constr 0 []`) or `Withdrawing { unlock_at }` (`Constr 1 [Int]`).

**Proof.** `validators/da-bond-pool.ak`:

- Supply. The mint handler accepts only one token of this name (87-91) in a
  transaction that spends `init_ref` (93); as in S1 it succeeds at most once
  and cannot burn.
- First write. The output at the redeemer's index has an inline datum and no
  reference script (94-101), the address `Script(policy)` with
  `stake_credential: None` (102-107), the datum `Bonded` (108-109) and a value
  of lovelace and the token only (110-115).
- Every later write. The spend handler requires its own input to hold the
  token (141-145). Each of its five arms ends in `continuing_pool_output`
  (31-52): inline datum, no reference script, `address == pool_address`,
  value of lovelace and the token only. The datum written is the spent datum
  unchanged (TopUp 165, Slash 217), `Withdrawing { upper + delay }` built by
  the validator (240-244), or `Bonded` (Cancel 262-264, Complete 288-290).
- No other path. A UTxO at the script without the token cannot be spent (145).

**Dropped on this fact.**

| Reader | Aiken check | Where |
| ------ | ----------- | ----- |
| `da_bond_pool` spend, every arm | cast of the spent datum to `DaBondPoolDatum` | `validators/da-bond-pool.ak:154` |
| same | exactly one input at the pool credential | `validators/da-bond-pool.ak:147-153`. Any second input there runs this script too and fails 141-145, there being one token. |
| same, continuing output | `address == pool_address` is checked as "is `Script(own)` with no stake credential" | `validators/da-bond-pool.ak:45` |
| `get_authentic_pool`, used by `da_verifier.committee` | payment credential is `Script(pool_policy_id)` | `lib/midgard/da-bond-pool.ak:81-82` |
| `get_authentic_pool_input`, used by `availability_challenge_yields.timeout` | payment credential of the pool input is `Script(pool_policy_id)`; the continued pool datum is compared with the spent one by parts, which equals `==` for the two shapes the fact allows | `lib/midgard/da-bond-pool.ak:100-101`, `:113-114` |
| same | cast of the datum, and the field count of `Bonded` in `pool_datum == Bonded` | `lib/midgard/da-bond-pool.ak:84`, `validators/da-verifier.ak:82`. Constructor 0 is still required. |
| `availability_challenge_yields.timeout` (`Timeout.hs`, `ppool`) | `outAddress == address` and `pnoReferenceScript outScript` on the continuing pool output; spending the S2 pool NFT forces `da_bond_pool.spend` (L15, L17), whose every arm enforces `pcontinuing` (`pscriptUnstaked`, `pnoReferenceScript`, `pisOnlyAsset`) | `lib/midgard/availability-challenge-validation.ak:960-965` |

## S3: the field-grammar certificate token

Token: `(field_grammar_certificate script hash, the certificate asset name)`.

**Fact.** Every UTxO holding this token is at the script and carries an inline
datum the validator itself computed: the `Complete` or `InProgress` result of
its own walk, with a checkpoint written by its own encoder.

**Proof.** `validators/field-grammar-certificate.ak`:

- Supply. `Open` mints exactly one token (96-104) into an output at the
  script whose datum is compared with the computed one. Only `Retire` burns,
  and it requires every quantity of the policy negative.
- No mixing. `Open` cannot share a transaction with a spend of this script:
  `Advance` forbids any mint of the policy (202) and `Reclaim` forbids an
  output holding the token (256-262).
- Every later write. `Advance` requires its own input to hold exactly one
  token (198-201) and the outputs to hold one between them (203-211), in an output
  whose datum is compared with the computed one (243-249). Two `Advance`s in
  one transaction would each need that one output, and value balance forbids
  a second token.
- No other path. A UTxO at the script without the token is no certificate:
  readers find a certificate by its token.

**Dropped on this fact.**

| Reader | Aiken check | Where |
| ------ | ----------- | ----- |
| `field_grammar_certificate` spend, `Advance` | of the spent datum's committed checkpoint: its length of 87 bytes, its 80-byte prefix against one rebuilt from the tx id, field index, commitment, total and count, its tag byte, `offset >= header_len`, and the waypoint list's length. Each is a property of every checkpoint the encoder writes. The supplied checkpoint is still compared with the committed digest, and the commitment with the datum's field hash. | `lib/midgard/native-tx-machine-walk-v1.ak:476-482`, `:1117`; `lib/midgard/field-grammar-certification-v1.ak:129-132` |

## S4: a script-decode record token sits over a datum the coordinator wrote

Token: `(script_decode_v1 policy, H)`, `H` the 28-byte script hash.

**Fact.** Every UTxO holding a token of this policy whose name equals the
first field of its inline datum is a record: it sits at the script, unstaked,
and its datum is exactly `Decoded` (constructor 0, five fields: bytes,
integer, integer, bytes, integer) or `Refused` (constructor 1, four fields:
bytes and three integers), as `record_of_v1` computed it. A `Refused` class
is 1 to 17, never 0.

**Proof.** `validators/script-decode-v1.ak`; port
`src/Midgard/Validators/ScriptDecode.hs`.

- Supply. The mint handler has two arms. `Bind` mints exactly
  `[("R" ++ H, 1)]`, a 29-byte name (266). `Finish` mints exactly `(H, 1)`
  with `("R" ++ H, -1)` (273-277) into an output at the script with no stake
  part and no reference script, holding exactly that one token of the policy,
  whose datum is compared whole with the computed record (278-285,
  `is_own_output` 140-155). Port: `pfinish`, `pfinishMint`, `pownOutput`,
  `precordOf` with `pisRecord` (constructor, exact field count, each field).
- No move. A record cannot be spent: the spend handler requires the input to
  hold exactly `"R" ++ field 0` (`run_of` 166-174; port `prun`), and a record
  holds `H`, its own field 0, a name one byte shorter. No arm burns `H`.
- No look-alike. A run UTxO holds `"R" ++ H` over a datum whose first field
  is `H` (written by `Bind`, kept by `Walk` 336-341), so the name is never
  that field. Any other UTxO holds no token of the policy.
- Class. A refusal's class is copied from the machine's `CRefused`, which
  only `refuse` and `initial_run_v1` write, from the constants 1 to 17
  (`lib/midgard/script-decode-v1.ak:38-70`, 408-410, 522); all six staker
  classes are ported and verified against these refusal sites.

**Dropped on this fact.**

| Reader | Aiken check | Where |
| ------ | ----------- | ----- |
| `record_at_v1` (`precordAt`) | `expect record: ScriptDecodeRecordV1 = raw_record`: constructor 0 or 1, field count, kind of every field | `lib/midgard/script-decode-v1.ak:129` |
| `record_script_hash_v1`, `item_record_class_v1` | the typed match on the constructor; the port reads field 0, and field 2 when the constructor is not 0 | `lib/midgard/script-decode-v1.ak:141-167` |
| `cek_execution_selection_yields.successor` (`ValidationMachine/Cek.hs:503-507`) | full cast of `Decoded` (fields 1 and 2, exact field count); the port checks constructor 0 and reads fields 0 (`script_hash`), 3 (`term_root`), and 4 (`phase2_class`) by position | `lib/midgard/validation-machine/cek.ak:642` |

## S5: a computation thread's state was written by a step of the thread

Token: `(computation_thread policy, category id ++ header hash)`.

**Fact.** In a deployment where every step script under the thread policy is
a port built on `Midgard.FaultProof.Step`, every UTxO holding a token of the
policy sits at a step script, and the state in its step datum is `None` as
`Init` wrote it at the category's first step, or the state the step whose
`Continue` created the UTxO computed and compared (the step that pays to its
`next` parameter, or the script itself for a step that loops).

**Proof.** `validators/computation-thread.ak` and
`lib/midgard/fraud-proofs/common.ak`; port `Midgard.FaultProof.Thread`,
`Midgard.FaultProof.Step`.

- Supply. `Init` mints exactly one token (126) into an output whose payment
  credential is the script the catalogue names for the category (88-102),
  with the datum exactly `StepDatum { prover, None }` (118; the port keeps
  that shape, see PORT-STATE "Shape checks kept"). `Success` (131-142) and
  `BurnForCancellation` (143-155) only burn.
- Every move. The UTxO is at a script, so it moves only when that step runs.
  A step's arms are `cancel` (474-538: the token burns), `finalize`
  (717-826: the token burns and the proof token is minted) and the
  continuation (`continue_with_value_rule` 637-716 with
  `validate_input_and_provide_output` 979-1051: one output at the next
  step's hash holds the token, under the state the step compares).
- One token per move. Names can repeat (decision 0002, 2.4a), and the Aiken
  skeleton counts no thread inputs, so in the Aiken build one transaction can
  cancel one thread and pay a same-named token to a key (PORT-STATE, "Aiken
  defects the port does not copy"). The port's skeleton refuses a step whose
  transaction spends another input holding a same-named token
  (`pthreadInput`), so no token leaves the step scripts.
- Premise. A token detached under the Aiken build, or any Aiken step script
  under the same thread policy, is outside the fact.

**Dropped on this fact.**

| Reader | Aiken check | Where |
| ------ | ----------- | ----- |
| `canonical_decodability/step_01`, `committed_field_shape/step_01`, a resumed walk | none dropped; the port departs from Aiken on cursors no batch writes: a negative offset fails where Aiken's clamping slice reads from byte 0, and from 2^63 the port ends in a verdict step 2 refuses where Aiken's slice fails. A batch writes an offset of 1, 2 or 3 or a position inside the preimage, and items owed above zero. | `lib/midgard/fraud-proofs/canonical-decodability/rule.ak`, `item_head_verdict_in` |

### S5 on validation-trace dispute threads

After `source_v1` the dispute uses a **case-policy** thread token. In the
configured deployment, `case_v1` (`CaseValidators.vtCaseV1`, Defend) mints
one token named by `pthreadTokenName caseId defVkh` into the configured
`game_v1` with the exact `popenThread` datum. VerifySource places the case
and bond tokens at their own scripts. Close and expiry burn tokens.
`pcontinueValidationTraceBody` authenticates the spent token with
`pthreadInput` (including same-name exclusion), preserves it and the expiry
header, and gives the next script hash and inline state to the current
step for comparison. Game enters `boundary_v1` with `penterResolution`.
Boundary routes the nonterminal `pprepareResolution` result by phase.
Timeout, terminal padding and expiry cannot enter a semantic resolver.

The SDK's `VALIDATION_TRACE_SEMANTIC_RESOLVER_GROUPS` assigns the following
readers only to their respective prepare steps. Each uses
`Resolution.prepareSelectedValidator`, checking the phase, selected output
hash and exact output of `pprepareSemanticResolution`. This checks
`presolutionStateIsWellFormed` (including distinct 32-byte high hashes),
the challenger successor hash and `pstructuralTransitionIsValid`. It writes
the prepared version, that resolution and a 32-byte `phashOneStepEvidence`
over the serialized pair of transition and auxiliary. These are all the
conditions of `ppreparedResolutionIsWellFormed`. Reopening the evidence
against this digest binds the very transition checked at preparation.

| Prepare step | Reader and omitted checks |
| --- | --- |
| `script_integrity_v1` | `script_integrity_{authentication,compact,witness_set,finalize}_semantic_v1` omit structural validation. `pcontinueWinningState` checks the evidence with no auxiliary and the ScriptIntegrity phase, so the stage predicate also omits its second phase check. |
| `cek_v1` | `cek_{execution_selection,context_step,core_step}_semantic_v1` omit prepared well-formedness. Each still checks the CEK phase and evidence digest before accepting its own semantic result. |
| `script_sources_v1` | `script_sources_stage_one_redeemer_envelope_v1` (resolver 82) omits prepared well-formedness and structural validation. It checks the ScriptSources phase and reopens both evidence fields. |

`script_sources_stage_one_redeemer_execution_settlement_v1` also omits the
prepared base cast and well-formedness check. The envelope step writes the
exact base and its `pcarrierIdentity` (hash of serialized base under the
resolution domain). Traversal and outer normalization preserve the envelope.
The source authenticator's `pexecutionOutput` commits the carrier, carrier
identity and envelope commitment via `pbaseProvenanceIdentityV1`. Every
executor requires that exact attestation at settlement via
`pexecutionOutputIsExact`. The redeemer supplies the envelope again, so
settlement **still** checks the ScriptSources carrier, recomputes the
identity and commitment in `penvelopeStateIsBoundV1`, and compares provenance
in `pexecutionAttestationIsBoundToEnvelopeV1`. This also excludes an
attestation from the shared CEK normalization path.

**Limit on transaction sources.** `vtSourceV1` authenticates the initial
source, but `CaseThread.prevealChallengerMidpoint` replaces the agreed low
hash when the two trace openings agree. It checks membership, without
replaying the prefix. `pprepareResolution` checks the opened state's shape
and hash. Structural validation preserves transaction fields across this
one edge only. Consequently S5 does not establish that an arbitrary midpoint
inherited the initial transaction ID and proof commitment or passed
CompactBinding. Matching `ptxProofCommitmentV1` to that midpoint alone cannot
replace source verification in InputSets, Signatures, PhaseANativeScripts,
PhaseAScriptPreconditions, ResolveInputs or ScriptSourcesLate78.

## S6: availability-challenge tokens (`DACH`, `DACT`, and `DT`)

Tokens: `(availability_challenge policy, "DACH" ‖ suffix)` (challenge record),
`(availability_challenge policy, "DACT" ‖ suffix)` (terminal accumulator), and
`(availability_challenge policy, "DT" ‖ suffix ‖ le2(idx))` (tranche thread
`0 <= idx < count <= 64`).

**Fact.** Each token is minted at most once (quantity 1) in a single one-shot
`OpenChallenge` transaction and carries disjoint 32-byte token names. Every
UTxO holding one of these tokens sits at `Script(availability_challenge)` with
no stake credential and no reference script, holds Ada and its sole policy
token only (`DACH` holds `challenge_record_lovelace`, `DACT` holds
`remaining_challenger_lovelace`), and carries an inline datum whose immutable
challenge metadata (`deployment_identity == hub_oracle_policy_id`, 28-byte
`header_hash`, 32-byte `challenge_asset_name`, `challenger`,
`response_deadline`) agrees across `DACH`, `DACT`, and every `DT`. `DACH`'s
`commitment` passed full canonical validation at creation and is never
rewritten; `DACT`'s `folded_terminal_accumulator` is always 32 bytes; and each
`DT_idx` carries `commitment.tranche_descriptors[idx]`.

**Proof.** `validators/availability-challenge.ak`,
`lib/midgard/availability-challenge-validation.ak`; ports
`Midgard.Validators.AvailabilityChallenge`,
`Midgard.Validators.AvailabilityChallengeYields.{Open,Settle,Close,Timeout}`,
`Midgard.Lib.AvailabilityClosing`:

- Supply and first write. `Open` derives the one-shot 32-byte `DACH` name from
  a spent output reference, validates the commitment and all `count <= 64`
  tranche descriptors canonically, verifies `da_commitment == blake2b_256(serialiseData(commitment))`
  on the state-queue node while setting `Some(Challenged { name })`, and mints
  `DACH`, `DACT`, and `DT_0 .. DT_{count-1}` into unstaked script outputs with
  no reference script, exact lovelace balances, and matching inline datums
  (`Open.hs:389-565`).
- Preserved invariants. `DACH` is never rewritten (only burned by `Close` or
  `Timeout`). `DACT` is rewritten only by `Settle` (preserving `di`, `hh`,
  `name`, `deadline`, `challenger`, `detached`, `ada == remaining`, 32-byte
  `folded`, script address, no reference script) and `DetachTerminal`
  (preserving address, value, no reference script, and all fields except
  `detached = True`), and burned only by `Close`/`Timeout`. Each `DT_idx` is
  rewritten only by `AdvanceTranche` (preserving `di`, `hh`, `name`,
  `descriptor`, `deadline`, `challenger`, script address, no reference script)
  and burned only by `Settle`.
- Non-collision. `"DACH"`, `"DACT"`, and `"DT"` are disjoint 32-byte prefixes;
  `DACT`/`DT` field 1 is the 28-byte `header_hash`, so authenticating
  `(own, field1(datum), 1)` uniquely identifies `DACH`.

**Dropped on this fact.**

| Reader | Aiken check | Where |
| ------ | ----------- | ----- |
| `availability_challenge_yields.settle` (`Settle.hs`) | canonical re-validation of `record.commitment`, walk of `descriptors` (`pindexFrom0 tNext descriptors`), `pthreadIs` (10 field comparisons), `plengthBS name == 32`, `plengthBS folded == 32`, and `pscriptUnstaked`/`pnoReferenceScript`/`padaOf`/repeated-field re-checks on spent/referenced `DACH`/`DACT`/`DT`; reads `di`/`hh`/`deadline`/`challenger` from authenticated `DACT` and `descriptor` directly from authenticated `DT` | `lib/midgard/availability-challenge-validation.ak:538-615` |
| `availability_challenge_yields.close`, `.timeout` (`Lib/AvailabilityClosing.hs`, `Timeout.hs`) | canonical walk of `record.commitment.descriptors` (computes `count = (payload + tranche - 1) / tranche` in O(1)), `plengthBS name == 32`, and `pscriptUnstaked`/`pnoReferenceScript`/`padaOf`/repeated-field (`di`/`hh`/`tName`/`challenger`/`deadline`) re-checks on spent `DACH`/`DACT`; and in `Timeout.hs` (`S6 + C3`), `pnodeChallenged` + commitment re-hashing, since `pboundRemoval` forces `state_queue.mint` + `remove_unavailable` to authenticate the unique spent block node carrying `Some(Challenged { name })`, which only `OpenChallenge` writes after hashing `record.commitment` | `lib/midgard/availability-challenge-validation.ak:661`, `:919`, `:980-1015` |

## S7: the upgradable protocol params NFT (`MIDGARD_PROTOCOL_PARAMS`)

Token: `(protocol_params script hash, "MIDGARD_PROTOCOL_PARAMS")`.

**Fact.** At most one UTxO holds this token; it holds exactly one. Under the
initial `protocol_params_updater.multisig` rewarding validator (prior to any
`FullUpgrade`), it sits at `Script(protocol_params)` with Ada and the NFT
only, no reference script, and an inline `MidgardProtocolParams` datum
(constructor 0, exact 8 fields) whose `updater_script_hash` is 28 bytes,
`min_fee_a`/`min_fee_b` and any `ScheduledFeeUpdate` fields lie in `[0, 2^64)`,
field 5 is `L1SlotConfigV1` (constructor 0, three JS-safe integers in
`[0, 2^53)`: `zero_time`, `zero_slot`, and positive `slot_length`), field 6 is
a valid 28-byte `protocol_treasury_credential`, and the last field
`operator_allow_list` is `None` or a strictly ascending unique list of 28-byte
key hashes.

**Proof.** `Midgard.Validators.ProtocolParams`,
`Midgard.Validators.ProtocolParamsUpdater`, `Midgard.Lib.ProtocolParams`:

- Supply. `protocol_params.mint` requires spending `init_ref` and minting
  strictly `[("MIDGARD_PROTOCOL_PARAMS", 1)]` under its own policy (no burn
  arm), into the unique output holding the token at `Script(own_policy)` with
  Ada + NFT only, no reference script, and `pcheckProtocolParamsDatum`.
- Spend delegation. `protocol_params.spend` requires the spent input to hold
  the NFT (quantity 1) and delegates via `pwithdrawalOf` to field 0
  (`updater_script_hash`) of its inline datum (L8, L15, L17).
- Updates. `protocol_params_updater.multisig.withdraw` requires multisig quorum
  and `updater_script_hash == ownHash` on both arms (`UpdateParameters` and
  `FullUpgrade`; there is no permissionless activation crank). `UpdateParameters`
  validates output custody, canonical datum shape, and timelocked fee rules
  (`min_fee_update_delay_ms = maturity + shift buffer`). Any future upgraded
  rewarding validator or `FullUpgrade` spending validator is authorized by the
  active governance quorum and maintains reader compatibility for the positional
  prefix fields.

**Dropped on this fact.**

| Reader | Dropped check | Where |
| ------ | ------------- | ----- |
| `pfindProtocolParamsDatum` and its fee, slot and combined projections | Readers authenticate the NFT in reference inputs once, then take fees at positions 2 and 3 and the slot configuration at 5 as needed. They can omit output address, value shape, reference script and full datum checks. | `min_fee/step_01`, `state_queue_yields.commit`, `invalid_range/step_01`, `validation_trace/source_v1`, `validation_trace/cek_context_tx_info` |

**Upgrade boundary.** Commit and adjudication both read the live
`MidgardProtocolParams` UTxO. Fee updates are multisig-only and timelocked by
challenge maturity plus a shift buffer so outstanding blocks can merge before
governance activates the new schedule; incompatible `l1_slot_config` changes
likewise require governance to coordinate draining outstanding blocks and
disputes before activating. The multisig enforces authorization, timelock, and
field bounds only.

## Trusted parameters

Not a cross-validator fact, but the same kind of removal:

| Validator | Aiken check | Why it is dropped |
| --------- | ----------- | ----------------- |
| `da_verifier.committee` | `bytearray.length(commitment.deployment_identity) == 28` (`lib/midgard/availability-challenge.ak:379`) | The validator requires `deployment_identity == hub_oracle_policy_id` (`validators/da-verifier.ak:138`), so the length is the length of a parameter. A parameter's width is not checked on chain (`docs/agents/contracts.md`). |
| `availability_challenge_yields.close`, `.timeout` | the same length check on the record commitment's `deployment_identity` (`lib/midgard/availability-challenge-validation.ak:661-662`, `:919-920`) | Both yields require the identity to equal their `hub_oracle_policy_id` parameter. |

## The yield's redeemer

Not a cross-validator fact either: a ledger fact that needs one premise about
the deployment.

| Validator | Aiken check | Why it is dropped |
| --------- | ----------- | ----------------- |
| `state_queue.mint` (four operational arms), `availability_challenge.spend`, `fee_accounts.spend`, `reserve.spend`, `computation_thread.mint`, `user_events/history*`, `min_ada/step_03`, and validation-trace semantic yield dispatchers (`value_and_mint`, `phase_a_native_scripts`, `script_sources_middle`, `resolve_inputs`) | a redeemer of `Withdraw(Script(yield))` exists (e.g. `lib/midgard/state-queue-yield.ak:51-54`, `lib/midgard/validation-semantic-yield-v1.ak`) | The arm already requires the yield script's withdrawal. L17: a withdrawal from a Plutus script has a redeemer. |

Premise: the UTxO that holds the role token of
`reference_script_auth_policy_id` carries a Plutus script. The auth policy is
a parameter and no validator in this repository places its tokens, so the
deployment does. If it placed a role token on a native script, the Aiken
check would refuse every transaction of that arm and the port would not; a
deployment that can do that can as well place the token on a Plutus script
that accepts everything, which neither build refuses.

## C: co-execution

### C1: the hub oracle policy runs whenever its tokens move, with one-shot supply 1

**Fact.** In a transaction whose mint field holds the hub oracle policy, the
policy holds exactly the hub oracle token and the correction-lock token, in
the same quantity, which is 1 or -1. Furthermore, total circulating supply of
each token is at most 1: minting (+1) succeeds at most once ever, so at most
one UTxO holds `MIDGARD_CORRECTION_LOCK` (and at most one holds
`MIDGARD_HUB_ORACLE`).

**Proof.** L17: the policy is in the mint field, so its script runs.
`validators/hub-oracle.ak:21-22` (port `Midgard.Validators.HubOracle`) requires
`hub_mint_set_is_exact` (`:7-17`: the policy's tokens are exactly
`[(lock, q), (hub, q)]` with `q` the hub token's quantity), `:24-28` requires
`q` to be 1 or -1, and `q == 1` requires spending `init_utxo` (`HubOracle.hs:40`).
An output reference is spent at most once, so `+1` runs at most once; `-1` only
burns. By Cardano ledger value conservation and L5 (positive output quantities),
once one lock input is spent with net mint `0`, exactly one output holds the
lock token; with net mint `-1`, zero outputs can hold it.

The reader's `hub_oracle_script_hash` parameter must be that policy; that is
deployment parameterization, which is trusted.

**Dropped on this fact.**

| Reader | Aiken check | Where |
| ------ | ----------- | ----- |
| `state_queue.mint`, `InitV1` | one lock token is minted | `validators/state-queue.ak:1367-1368`; one hub token is required at `:1379-1384` |
| `state_queue.mint`, `Deinit` | one lock token is burned | `validators/state-queue.ak:1411-1412`; the hub token's burn is required at `:1402` |
| `correction_lock.spend` | scanning other inputs for a second lock token (`pownLock`), tail-scanning outputs after the first lock output (`pnoHolderOut` in `Correct`), and scanning outputs on `Deinit` (`pnoHolderOut` with mint `-1`); plus tail-scanning inputs for a second `DACH` challenge record under S6 (`pnoHolderIn` in `pchallengeExpired`) | `validators/correction-lock.ak:119-145`, `:234-262` |

### C2: a history list's script runs its observer whenever its tokens or inputs move

**Fact.** In a transaction in which the observer of one kind's event history
(deposit or withdrawal) does not withdraw, nothing of that kind moves: no
input sits at that kind's list script, and that kind's policy is not in the
mint field.

**Proof.** `validators/user-events/history.ak` is one script per kind, policy
and spending validator at once.

- Mint. The mint handler requires the script's own zero withdrawal (`:52-57`).
  L15 and L17: the policy is in the mint field only if this handler runs.
- Spend. The spend handler requires the zero withdrawal of the spent input's
  payment credential (`:44-50`), which is the script itself (L15). So an input
  at the script, staked or not, forces the withdrawal.
- Tokens elsewhere. A token of the policy exists only in a node at the list
  address: every insert and replace pins the written value
  (`lib/midgard/event-history/mutation.ak:96-97`, `:121-122`, `:151-152`),
  and remove and retire burn exactly (`:504`, `:554-555`).

Premise: hub datum fields 7 and 8 name this deployment's two history scripts.
That is deployment parameterization, which is trusted.

**Dropped on this fact.**

| Reader | Aiken check | Where |
| ------ | ----------- | ----- |
| `user_events/history.history`, every operation, when the other kind's observer has no withdrawal | no mint of the other kind's policy, and no input at `Script(other)` or holding its token | `lib/midgard/event-history/output-claims.ak:152-161` |

### C3: the state-queue mint policy and its arm's yield run together

**Fact.** In a transaction whose state-queue mint redeemer is
`CommitBlockHeader`, `RemoveFraudulentBlockHeader`,
`RemoveUnavailableBlockAfterTimeout` or `MergeToConfirmedStateV1`, the mint
policy and that arm's yield both run, and both read that redeemer.

**Proof.** Mint to yield: each of the four arms requires the zero withdrawal
of the script whose hash is the reference script of the reference input
holding that arm's role token (`lib/midgard/state-queue-yield.ak:23-50`), and
L17 runs it. Yield to mint: each yield takes the redeemer of
`Mint(state_queue_policy_id)` and refuses another constructor; L10 refuses a
minting redeemer whose policy is not in the mint field, and L17 runs that
policy.

Premise: the role tokens sit on this deployment's yields, and each yield's
`state_queue_policy_id` is the mint policy. That is deployment
parameterization, which is trusted (as for "The yield's redeemer").

**Dropped on this fact.**

| Reader | Aiken check | Where |
| ------ | ----------- | ----- |
| `state_queue.mint`, the four operational arms | the cast of the redeemer past field 0: field count, kinds, nested approaches | `validators/state-queue.ak:1350`; each yield keeps them exactly |
| the four yields | the kind of field 0, `yield_to_ref_input_index` | `validators/state-queue-yields.ak:35`, `:76`, `:117`, `:160` (`expect ..: MintRedeemer`); the mint policy reads it as an integer |

### C4: a script-decode staker steps only reachable machines

**Fact.** In a transaction where `script_decode_v1.spend` accepts `Walk`, every
machine a class staker (of the six named by `stakers`) steps is the initial
machine of `initial_run_v1` or a class step's output; every frame it pops was
pushed by a class step; its `base` is a root a step committed; its script bytes
are the bound run's. Hence every hash such a machine or frame carries is a
blake2b_256 output, every count is within the decoder's own limits, and every
blob frontier is the empty one grown by `append_chunk_v1` of full 4,095-byte
chunks. Outside a `Walk`, a staker's withdrawal is read by no script.

**Proof.** `validators/script-decode-v1.ak`, `lib/midgard/script-decode-v1.ak`:

- Runs. `"R" ‖ H` is minted only by `Bind`, onto one own output whose datum is
  `initial_run_v1` (258-265, no own input 255); `Walk` moves it to one output
  holding only it, header fields copied, `data_hash(next_machine) == to`
  (308-346); only `Finish` burns it (279-283, a terminal machine). So a spent
  run's machine is the initial one or the end of an accepted chain.
- Chain. `Walk` starts at `data_hash(machine)` (316) and reads links only from
  redeemers under `Withdraw(Script(s))`, `s` in `stakers`, each naming the spent
  reference (177-200, 193); `follow`/`take_link` tile positions 0..n-1, each
  `from` the previous `to` (202-251, 206). L10 and L17: each such staker runs on
  that redeemer. `links_hold` binds segment k's machine to link k's `from` (409)
  and its class step to `to` (411). By induction on k, collision resistance of
  blake2b_256 over `serialise_data` (injective) makes segment k's machine the
  step output of segment k-1.
- Frames. A step opens `reveals` over `base` against the stack root
  (355-366, 976); `push_stack_root` hashes `domain ‖ serialise(frame) ‖ below`
  (340). `serialise(frame)` is one self-delimiting CBOR item, so equal preimages
  fix the frame and the root below: each revealed frame is one a step pushed and
  `base` is a committed root; going below the bottom needs a preimage of
  `empty_stack_root`.
- Bytes. `stake` binds the staged bytes to `run.script_hash` by blake2b_224
  (386). A Word64 has at most one bit in its tenth group (1313); builtins over
  100 (1371), constr fields over 1,024 (1539), type lists over 32 tags (1963)
  and keys over 32 bytes (2890) are refused before any hash takes them; other
  counts are bounded by the script's bits, below 2^32 since the bytes are
  concatenated in one transaction.
- Readers. The family's records are read by `record_at_v1` through the token
  `Finish` mints (fraud-proofs `witness-script-decoding/step-02`,
  `output-reference-script-decoding/step-04`,
  `validation-trace/cek-execution-selection-yields`); nothing reads a staker.

Premises: `stakers` names the six class stakers (deployment parameterization,
which is trusted), and every class step, Aiken or port, writes Aiken's machine
on a reachable machine (each port's differential cases; a port that drops a
check on C4 must keep this). All six class stakers' ports (term, bytes, list,
data, value, fold) were checked: each writes Aiken's machine on every tick,
refusals included, and all 91 golden rows (2,292 Walks) replay end-to-end
across all six ported classes.

**Dropped on this fact.**

| Reader | Aiken check | Where |
| ------ | ----------- | ----- |
| term staker | `expect_hash` of every term-hash argument, `expect_uint64` (index, tag), `expect_uint32` (counts), builtin tag in 0..100 | `lib/midgard/cek-proof-v1.ak:58-72`, `:78-196` |
| term staker | `hash_sequence_node_v1`: `length > 0`, both hashes, `uint32` | `cek-proof-v1.ak:299-313` |
| term, bytes stakers | `hash_blob_chunk_v1` length at most 4,095; `hash_blob_branch_v1` hashes and `uint64` | `cek-data-v1.ak:30-49`, `cek-proof-v1.ak:455-467` |
| term, bytes stakers | `IntegerData` and `BytesData` preimage hash and widths; `bytes_data_summary_v1` length and root; `bytes_data_cbor_length_v1`, `bytes_header_length` | `cek-data-v1.ak:189-257`, `:351-377`, `:849-856` |
| term (magnitude sink), bytes (blob sink) | `frontier_is_well_formed` and the preconditions of `append_chunk_root_v1`, the check in `finalize_v1`, `power_of_two` | `cek-blob-frontier-v1.ak:76-89`, `:124-155`, `:188-197` |
| term, bytes stakers | Bool and frame fields read by position, the open flag and untouched parts carried as given | (typed reads of `Machine`, `Frame`, `Control`) |
| list staker | `FValueList.array` and the asset frames' `invalid` carried as given where Aiken reads and re-writes the Bool; the `count`, `memory`, `total` and `currency` fields carried as given into the fold and next-entry controls. Every step that pushes these frames writes a canonical Bool. | (typed reads of `Frame` in `tick_list_bit`, `tick_asset_outer_bit`, `tick_asset_inner_bit`) |
| data staker | `fold_one`'s `expect FPairEntry` / `expect FValueItem`: above `FDataRoot` only data ticks push, `deliver` puts exactly one item or pair entry under each re-pushed container frame, and the fold pops exactly as many as it counted; the value class's frames sit below `FDataRoot`, which only `deliver` pops | `lib/midgard/script-decode-v1.ak:2545`, `:2556` |
| data staker | `expect_hash`, `expect_uint32`/`uint64` and the constructor bounds in `prepend_data_pair_summary_v1` and the list, small-constructor, large-constructor and map summaries. Roots are blake2b outputs; `FDataList.constructor` is -1 or in [0, 2^64), written by `open_list` and carried unchanged by `deliver`, `data_break` and the fold; counts rise by one per delivered item and CBOR lengths and memory are linear in the bytes read, so all stay below 2^32 | `lib/midgard/cek-data-v1.ak:156-170`, `:701-830` |
| data staker | the blob and magnitude sinks' frontier checks and `bytes_data_summary_v1`'s, as for the term and bytes stakers; the Bools and frame fields read by position and carried as given (`indefinite`, `pairs`, `break_after`, `remaining`, `count`, `constructor`, and `FDataMap.key`, a summary carried into `FPairEntry`) | (as the rows above; typed reads of `Frame`) |
| value staker | `expect_hash` on `type_hash` and `summary.root` in `hash_constant_value_v1` (written by `tick_types` and by step summaries); `FValueList.array` and `FValueList.count` carried as given where Aiken reads and re-writes them; `FValuePairFirst.second` and `FValuePairSecond.first` read by position and carried | `lib/midgard/cek-proof-v1.ak:196-212`; typed reads of `Frame` in `ascend` |
| fold staker | `expect_hash` and `uint32` range checks in `prepend_data_pair_summary_v1`, `map_data_summary_v1`, `short_bytes_summary` and `hash_constant_value_v1` (all roots are blake2b outputs, counts and lengths are linear in one script's bytes, and currency keys are at most 32 bytes); lazy run-folder compilation on `FValueRun` instead of `run_fold` entry (`NextList.element` was built by `parse_type`); `FAssetOuter.previous` carried as given | `lib/midgard/cek-data-v1.ak:701-724`, `:817-829`; `lib/midgard/cek-proof-v1.ak:196-212`; `lib/midgard/script-decode-v1.ak:1182`, `:2581-2765` |

Kept: the stack-root opening, the class predicate, `from` and `to`, the
staged-bytes hash and every refusal class of the decoder.

### C5: a Phase A foreign item yield completes a witness script

The SDK applies the item dispatcher's script hash to the foreign yield.
`itemYieldValidator` uses `puniquePhaseADispatch` to select the unique
spent input at that hash and its spend redeemer. `pcontinueAction` requires
Continue, excluding expiry. The spending validator must run (L17) and
`pverifyPhaseANativeItemDispatchV1` reads the same transition at action
field 2. It requires stage zero. Both forms of the control check require
a positive stage for nonempty continuation bytes. Thus stage zero needs
no inner decode or second emptiness check, and the foreign yield can call
`pcompleteWitnessScript` directly. The aggregate scanner's item branch
checks stage zero itself.

The advance step separately supports execution mode. For nonempty bytes
it verifies the continuation even on script rejection. The carried check
requires one script, zero seen and no non-native script. On success
`pphaseANativeContinuationIsBound` establishes exact canonical control
bytes, a 32-byte schedule hash and cursor below count. The last three
fields encode as the two serialized integers followed by `58 20` and the
hash. `pnativeScriptsSuccessorRaw` subtracts the length of the **old**
integer pair plus 34, preserves the preceding bytes and serializes the
incremented cursor with the same bitmap and hash. This gives the full
encoder's bytes even when the new integer has a different width.

## S8: event history list nodes (`deposit` / `withdrawal`)

Token: `(history policy, "")` for the list root, or `(history policy, key)`
with 32-byte `key` for a filler or order node.

**Fact.** Every UTxO holding a token `(policy, name, 1)` under a kind's event
history policy (`deposit` or `withdrawal`) sits at the list's enterprise
address `Script(policy)` with no stake credential and no reference script; its
datum is an inline four-field `Link { position, next, protected_until, payload }`
(constructor 0) with `0 <= protected_until <= max_protection_time`, `position`
equal to `Root` (`name == ""`, `payload == RootContent`) or `Key(name)`
(`len(name) == 32`, `payload` is `Filler` or `Order`), and `next` equal to
`None` or `Some(successor)` with `len(successor) == 32` and
`position == Root || name < successor`.

**Proof.** `Midgard.Validators.UserEvents.History`,
`Midgard.Validators.UserEvents.HistoryRetirement`, and C2:

- Supply. Every mint or burn of `policy` requires `history.withdraw` (C2).
  `Initialize` spends the one-shot `nonce` with zero own inputs, mints strictly
  `[("", 1)]`, and writes the root through `pwrittenLink` (`scriptUnstaked own`,
  `pnoReferenceScript`, exact 4-field inline `Link { Root, None, protected_until,
  RootContent }` with `0 <= protected_until <= max_protection_time`).
  `InsertFiller` / `InsertOrder` mints strictly `[(key, 1)]` (`len(key) == 32`)
  into a `pwrittenLink` node with `Key(key)`, `Filler` or `Order` payload,
  valid `protected_until`, and `next == pred.next` preserving `key < nextKey`.
  `ReclaimFiller` and `RetireOrders` (`HistoryRetirement.premove`) only burn
  (`-1`).
- Every move. By C2, any spend of a UTxO holding a token of `policy` runs
  `history.withdraw`. Every continuing or promoted node is written either by
  `History.pwrittenLink` / `pcontinued` (`scriptUnstaked own`,
  `pnoReferenceScript`, exact 4-field inline `Link`, valid `protected_until`,
  order-preserving `next`) or by `HistoryRetirement.premove` (`contAddress ==
  listAddress`, `pnoReferenceScript contReference`, `contValue == value`, exact
  4-field inline `Link` with `finalNext` preserving `pred.name < finalNext` by
  transitivity along the removed chain and `0 <= pred.prot <= lower <= upper <=
  protected_until <= max_protection_time`).
- No other path. No token of `policy` can be minted or moved outside these
  arms (C2).

**Dropped on this fact.**

| Reader | Dropped check | Where |
| ------ | ------------- | ----- |
| `user_events/history.history` (`pspentNode`) | `scriptUnstaked own address`, `pnoReferenceScript`, `0 <= prot <= maxProtectionTime`, `len(name) == 32`, `len(successor) == 32`, `name < successor` on spent authenticated nodes | `History.hs` (`pspentNode`) |
| `user_events/history_retirement.retirement_observer` (`premove`) | `address == listAddress` (`equalsData`) and `pnoReferenceScript` on spent authenticated predecessors and removed nodes (kept on every continued predecessor output) | `HistoryRetirement.hs` (`premove`) |
| `user_events/history_data.retention` (`preclaim`, `pabsent`) | `address == listAddress` (`equalsData`, plus hub fields 17/18), `pnoReferenceScript`, `protected_until` bounds, `contentTag` role checks (`RootContent` / `contentTag /= 0`), `len(key/successor) == 32`, `key < successor` on referenced authenticated nodes | `HistoryData.hs` (`preclaim`, `pabsent`) |

Kept: the token authentication (`singleToken` / `phasPolicySingleton` /
`pstripNft` / `pisSingleToken`) on every spent or referenced node, `len(target)
== 32` in `HistoryData.hs`, and all checks on every newly written or continued
output.

## Unreachable Aiken validators

- **`fraud_proofs/validation_trace/cek_context_finalize_observe.main` (7 B
  `perror`):** Unreachable in both Aiken and Plutarch. Its Aiken body calls
  `script_purpose_summary_v1(3, script_hash, subject, False)` (`purpose_kind == 3`
  is Midgard `Receive`, forbidden for Plutus V3 at
  `ValidationMachine/Cek.hs:494-500`), which unconditionally returns `None`, so
  no transaction can ever be accepted by it. Plutus V3 withdraw/observe scripts
  use `purpose_kind == 2` (`cek_context_finalize_withdraw.main`).
