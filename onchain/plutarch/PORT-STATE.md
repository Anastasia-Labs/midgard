# Midgard Plutarch on-chain contracts: technical reference

Status: **canonical pure-Plutarch deployment** (**595** active blueprint
validators / **1,201** handlers). All deployment profiles, verifier hash pins,
CIP-57 blueprint exports (`blueprint-schema.json`), off-chain SDK/challenger
wiring, and Haskell test suites (`midgard-tests`) run 100% standalone on
Plutarch with zero Aiken dependency.

## Architecture & design rules

Each validator in `Midgard.Scripts` is exported with its CIP-57 interface
(parameter order and encoding, datum and redeemer encodings, token names,
handlers) via `midgard-export`, merging ABI metadata from
`blueprint-schema.json`. Historical equivalence rules and design decisions from
the initial port:

- **Standalone verification (`tests/Testing/Differential.hs` & `tests/Testing/Probe.hs`):**
  Every validator is verified with accepting, rejecting, `ShapeOnly`,
  `ProvenRedundant`, and `AikenDefect` (hardened rejection) cases plus PV11
  Plutus V3 deserialisation, `< 15,872 B` script size limits, and variant-E
  CPU/memory budget accounting. Kernel libraries are verified via
  `tests/Kernels/` and real emulator transactions via `tests/Captured.hs`.
- **A check is removed only with a citation.** Ledger facts are documented in
  [docs/ledger-invariants.md](docs/ledger-invariants.md) (ids `L1`–`L18`).
  State-token and co-execution facts are documented in
  [docs/cross-validator-facts.md](docs/cross-validator-facts.md) (ids `S1`–`S6`
  and `C1`–`C4`), with every dropped check listed alongside its proof. A test
  case refused only by a dropped check is classified as `ProvenRedundant "<id>"`
  in the harness and printed in the suite report.
- **D1: no whole-redeemer or whole-datum shape validation.** A port reads the
  redeemer fields it uses and nothing more; it does not reproduce Aiken's
  whole-redeemer cast. What the pinned Aiken compiler checks on casts is pinned
  by `tests/Validators/CastProbe.hs`: a handler's typed redeemer,
  `expect x: T = data`, and `if data is T` each check constructor index, exact
  field count, and the kind of every field (nested types included, read or
  not); `Pairs` keys may repeat and be unsorted.
  - A shape check is kept only where its absence is exploitable in that
    validator and arm, with the concrete exploit documented at the site and in
    "Shape checks kept" below.
  - Fields that are used remain checked: the constructor index that selects an
    arm, every read field value, any list whose length or order the logic
    relies on, and any redeemer or datum read by another script or strict
    off-chain decoder.
  - Datums: Aiken performs no cast on a spend handler's typed datum (reading
    fields by position). For an *output* datum written by a transaction, shape
    checks are retained wherever a malformed stored datum could later be
    exploited or brick the UTxO.
  - Harness: a case where Aiken rejects for redeemer shape alone and the port
    accepts is `ShapeOnly "<why harmless>"` in `Testing.Differential`. Every
    `ShapeOnly` reason stands on its own without assuming another script's cast
    refuses the transaction.
- **D2: known Aiken soundness defects are not copied.** Where an Aiken
  validator accepts an exploitable transaction by a defect, the port refuses
  it. Each such divergence is recorded under "Aiken defects the port does not
  copy" below and pinned by an `AikenDefect "<defect>"` case in the harness
  (Aiken accepts, port rejects).
- **No parameter-only checks** are added on chain (deployment parameterization
  is trusted).
- **Cost model.** Budgets are measured with `plutus-core` 1.65.0.0's
  semantics-variant-E default cost model (protocol version 11).

## What the cost model says (variant E)

| Operation                                   | CPU                    |
| ------------------------------------------- | ---------------------- |
| any machine step (var, lam, apply, case...) | 16,000                 |
| `headList` / `tailList`                     | 83,150 / 81,663        |
| `fstPair` / `sndPair`                       | 141,895 / 141,992      |
| `unConstrData`, `unMapData`, `unListData`   | ~25,000                |
| `unIData`, `unBData`                        | ~20,500                |
| `equalsData`                                | 898,148 + 27,279·n     |
| `equalsByteString`                          | ~31,000 to 60,000      |
| `equalsInteger`                             | 51,775 + 558·n         |
| `dropList n`                                | 116,711 + 1,957·n      |
| `lookupCoin`                                | 219,951 + 9,444·n      |
| `unValueData`                               | ~95,933 per entry      |
| `serialiseData`                             | 955,506 + 213,312·n    |

Consequences applied across the port:

1. Destructure lists and pairs with `case` (`pnonEmpty`, `punpair`, `pconstr`
   in `Midgard.Lib.Data`): one `case` binds head and tail, or both halves of a
   pair, for ~48,000 CPU vs 165,000–284,000 for the builtin pair.
2. Avoid `equalsData` (~1M CPU) on small values; unwrap to bytes or integers
   and compare directly.
3. `dropList` beats a chain of `case` skips only from five skipped elements.
4. Dispatch on dense constructor or tag integers with `case` (`pcaseInt`).
5. Two ledger-built addresses are cheaper to compare as whole `Data` than
   part-by-part (`scheduler.spend`: 658k CPU, 11k memory, and 89 bytes saved).
   A single-level credential is cheaper by parts.
6. Conjunction and disjunction come from `Midgard.Lib.Data` (`#&&`, `#||` via
   `case` on the first operand), never `Plutarch.Prelude` (which applies a
   hoisted function to a delayed operand), saving ~9% CPU and ~3% bytes across
   scripts. `pinvert` and `pguardNot` replace `pnot`.

## Toolchain, build, and test

- **Haskell stack:** GHC 9.6.6 with the pins in `cabal.project`
  (`plutus-core`, `plutus-ledger-api`, and `plutus-tx` 1.65.0.0; Plutarch
  1.14.0 fork pin; protocol-version-11 Van Rossem builtins). The Nix flake has
  not been built since the toolchain update; `cabal` is the verified build
  path.
- **Plutarch blueprint & CIP-57 schema:** `midgard-export` compiles all 595
  active validators (`1,201` handlers) and attaches CIP-57 metadata from
  [blueprint-schema.json](blueprint-schema.json). `pnpm --dir demo deployment:build preprod-testing`
  writes `onchain/plutarch/plutus.json` (gitignored) alongside its
  `.deployment.json` stamp.
- **Standalone Haskell test suite:** `cabal test midgard-tests` runs all
  54,714 validator, kernel, expiry, L1-completability, adversarial-matrix, and
  captured-transaction tests directly on Plutarch with zero external blueprint
  dependency.
- **Captured emulator transactions:** `tests/fixtures/captured/` holds real
  transactions captured from the emulator suites (`tools/capture/`).
  `tests/Captured.hs` replays all 450 real redeemers across 44 titles (plus 29
  always-succeeds stubs, 0 unmapped) directly on Plutarch within recorded tx
  limits and evaluates bounded structure-preserving mutants.

```sh
cabal build all
cabal test midgard-tests --test-show-details=direct
cabal run midgard-export -- [--profile <name>] [--schema <path>] plutus.json
cabal run midgard-export -- --print-pins
```

## Aiken defects the port does not copy

| Validator | Defect in the Aiken build | What the port does |
| --------- | ------------------------- | ------------------ |
| `scheduler.spend`, `RewindDueToSkippedOperator` | `validators/scheduler.ak:282-297` binds the inactivity validation (strike on the skipped operator, an undelivered user event, the threshold) with a `let` whose result is used only on the `None` branch of the last-node option (`:322`). Aiken bindings are lazy, so with `Some(last node)` none of it runs: anyone can move the first active operator's shift to the last operator at any time when no registered operator can activate. | Runs the inactivity validation on both branches. The Aiken source is unchanged. |
| `availability_challenge.spend`, `ConsumeCarrier` | `validate_consume_carrier` (`lib/midgard/availability-challenge-validation.ak:1099-1119`) checks nothing about its own input or where the named thread input sits. Any UTxO at the availability script (carrier, terminal accumulator, challenge record, tranche thread) can be spent beside an input at any script whose spend redeemer has the shape of `AdvanceTranche` with `Some(i)` naming it, allowing a withholding committee or challenger to forge terminals, drain bonds/carriers, or strand challenges. | Requires the named thread input's payment credential to be this script, so `AdvanceTranche` runs on it, verifies the tranche token, and authenticates the released carrier. |
| Fraud-proof step skeleton: `cancel`, `continue`, `finalize` (`lib/midgard/fraud-proofs/common.ak:474-517`, `:717`, `:979`), with `computation_thread.mint` and `fraud_proof.mint` | Thread tokens are named `category ++ header hash` and duplicate `Init`s for the same block and category are allowed (decision 0002, 2.4a), so two UTxOs can carry the same token name. `cancel` checks only its own input's token and a single burn of that name; one transaction can cancel two same-named threads, burn one token, and detach the second to a key address, after which `fraud_proof.mint` accepts a `Success` burn of the detached token to forge a fraud proof against any honest block. Two continues or finalizes can share one output the same way. | `Midgard.FaultProof.Thread.pthreadInput` refuses any step whose transaction spends another input holding a same-named token under the thread policy (so no token can leave the step scripts in a pure-Plutarch deployment). |
| `ledger_output_scan_v1.step_optional_field` (`lib/midgard/ledger-output-scan-v1.ak:657-731`) | When `map_entry_count == 4` and `optional_field_count == 1` (after scanning key `2`), execution takes the `else` branch shared with 3-entry maps and accepts a second key `2` instead of requiring key `3`. A non-canonical 4-entry output `{0: addr, 1: value, 2: datum1, 2: datum2}` scans to `terminal_is_exact_v1 == True`, whereas `demo/midgard-core/src/codec/output.ts:95-97` and `ledger_output_v1.decode_canonical_output` strictly reject it. | `Midgard.Lib.LedgerOutput.Scan` requires `optional_field_count == 0` before accepting key `2`, rejecting duplicate key `2` in 4-entry maps (pinned by `Kernels.LedgerOutputScan` and an `AikenDefect` case in `TransactionOutputNonCanonical`). `demo/midgard-core/src/ledger-output-scan.step-asset.ts:303` has been aligned with the same `control.optionalFieldCount === 0` check. |
| `cek_machine_v1.value_is_lambda_or_builtin` (`lib/midgard/cek-machine-v1.ak:504-510`) | Checks only `tag == 1 || tag == 4` without verifying `forces_remaining == 0` on `BuiltinValue`. Applying a value argument to an unforced polymorphic builtin (e.g. `[ (builtin ifThenElse) (con bool True) ]`) fails both `ReturnApplyBuiltin` (`forces == 0` false) and `ReturnApplyInvalid` / `ReturnApplyValueInvalid` (`value_is_lambda_or_builtin` true), leaving no valid L1 CEK transition. | `Midgard.Lib.Cek.Machine.Core.pvalueIsLambdaOrBuiltin` checks `tag == 1 || (tag == 4 && forces_remaining == 0)`, accepting `ReturnApplyInvalid` and `ReturnApplyValueInvalid` on unforced polymorphic builtins (pinned by `Kernels.CekMachine1`). |
| `cek_builtin_v1` `bls12_381_G1/G2_multiScalarMul` (`lib/midgard/cek-builtin-v1.ak:3163-3210`) | Uncompresses every point in `points` unconditionally before calling `multiScalarMul`, even when `scalars` is shorter. Passing trailing points beyond `len(scalars)` triggers unnecessary ~53M–75M CPU uncompressions per trailing point and can blow L1's 10B CPU budget inside the 9,215 B direct bound. | `Midgard.Lib.Cek.Builtin.Direct` zips `scalars` and `points` so only `min(len(scalars), len(points))` points are uncompressed (pinned by `Kernels.Cek3`), and equal-length heavy calls (e.g., 120 G1 / 65 G2 points) complete end-to-end across multiple hops via `cek_core_staged_msm_loop`. |
| `missing_signature` (`step_02`, `step_03`, `step_04`) — **7a** | `missing_signature/step_03` requires a `vkey` preimage whose `blake2b_224` equals the missing required-signer hash, making it unprovable on L1 if the operator commits an unrevealed 28-byte hash. | Retired `missing_signature/step_03.main.{spend,else}` and wired `step_02` directly to `step_04` carrying the 28-byte `missing_hash`. `step_04` checks `blake2b_224(vk) /= missing_hash || not (verifyEd25519(vk, tx_id, sig))`, running zero Ed25519 verifications on normal absent-signer scans while convicting unrevealable hashes and forged-signature decoys alike. |
| `native_script_invalid` (`step_02`–`step_05`) — **7b** | Staged pushdown evaluation (`native_tx_script_pushdown_v1`) caps native scripts at 32 nodes / depth 16 and requires `script_item_cbor` inline in `step_03` / `step_05` (~15.5 KB L1 limit), whereas L2 allows 16,384 nodes / depth 16,384 / 32,768 B; `step_03` `StartStaged` also locks out staged evaluation for `<= 1,024 B` / `<= 28-witness` scripts (allowing adversarial deep nesting inside 1,024 B to blow `DirectFinalize`), and Dir-B `step_02` rejects Plutus V3/V4 (`lang /= 0`) witnesses. | Migrated `step_02`–`step_05` to `BoundedItem` chunk commitments (`itemComm`, `idx`, `payLen`), dropped `script_cbor` and the `StartStaged` mutual-exclusion lockout from `step_03`, routed Dir-B `lang /= 0` script witnesses in `step_02` to `absentOk` (matching `execution_native_script_invalid`), extracted the shared `Midgard.FaultProof.NativeScriptEval` paged evaluator (`NativeScript.Scan` + `ChunkProofV1`, shared with `execution_native_script_invalid/evaluate.main`), and deleted `Midgard.Lib.NativeScript.Pushdown`. Single-party linear `step_05` now handles up to 32,768 B multi-chunk scripts, 16,384 nodes, and 16,384 depth (verified on 32-key multisig, depth-20 nested, 330-deep `all(...)`, and 32,765 B multi-chunk scripts). |
| `protected_output_signer_missing/step_02` & `network_id/step_02` — **7c** | Decode the full `O(N_assets)` output value and datum via `decode_midgard_tx_output_cbor` even though both validators read only the address, causing wrongful-rejection crashes on forced outputs carrying non-canonical value/datum tails and high ExUnits on multi-asset outputs. | Added `pdecodeMidgardTxOutputAddressCbor` in `Midgard.Lib.NativeTx.Components.Decode`, decoding only the O(1) output address prefix (`a2..a4`, `00 58 <len>`) while verifying `4 + addrLen <= len(bytes)`. |
| `cek_core_bls_final` & `cek_core_staged_bls_final_loop` (`bls12_381_finalVerify`, tag 70) + O(1) / staged semantic builtin routes — **6a / 6b-Part1 / Group 16** | `maxDirectBlsMillerLoopLeaves = 10` caps direct `bls12_381_finalVerify` at 10 `millerLoop` leaves / depth 10; `cek_core_semantic_failure_material` omits `constrData` (37) out-of-range index failures at any size (calling `verify_semantic_failure_material` instead of `verify_semantic_builtin_failure_v1`); `chooseList` (31), `nullList` (35), and `mkCons` (32) abort on `> 9,215 B` non-flat lists; and `trace` (28), `lengthOfArray` (89), `listToArray` (90), `valueData` (98), `G1/G2_hashToGroup` (60, 67 `> 9,215 B` msg success and `dst > 255` failure), `G1/G2_uncompress` (59, 66 `> 9,215 B` failure), `expModInteger` (`m <= 0`), and `G1/G2_scalarMul` (56, 63 scalar bounds) had no semantic route beyond the 9,215 B direct payload cap. | Added `cek_core_staged_bls_final_loop` (Group 16, 593rd active validator, 9,815 B) implementing multi-hop staged `bls12_381_finalVerify` DAG folding with Fp12 pairing fallback (removing the 20-leaf single-tx direct cap while keeping the 20-leaf fast path in `cek_core_bls_final`); wired `constrData` (37) `pconstrDataIndexFails` and O(1) `G1/G2_uncompress` (59, 66 `len /= 48/96`) uncharged failures into `cek_core_semantic_failure_material` (keeping 48 B / 96 B curve-invalid failures on `cek_core_failure_bls_uncompress`); made `chooseList` (31), `nullList` (35), and `mkCons` (32) O(1) on arbitrary nested compacted lists in `cek_core_semantic_list_construct`; routed `G1/G2_hashToGroup` (60, 67) `9.2..64 KB` message success through `cek_core_staged_bytes`; and added O(1) semantic success/failure routes for `trace`, `lengthOfArray`, `listToArray`, `valueData`, `G1/G2_hashToGroup` (`dst > 255`), `expModInteger` (`m <= 0`), and `G1/G2_scalarMul` out-of-bound failures. |
| Wave-5 multi-step CEK loop validators & full reachability (`6b-Part2`, `6c`, Trigger B) | Previously, all 14 PV11 builtins (tags 87–100) were direct-only (`<= 9,215 B`, and equal-length `G1/G2_multiScalarMul` exceeded 10B L1 CPU around ~120 G1 / ~65 G2 points), semantic `List` / `Pair` / `case`-on-constant failed above 9,215 B for non-flat element types, and `cek_core_semantic_failure_roots` hardcoded only 3 failure script parameters. | Added six 2-parameter (`settle_script_hash`, `computation_thread_policy_id`) multi-step CEK validators (every script strictly `< 15,872 B`, registered in `blueprint-schema.json`) and wired complete reachability: `psemanticGroupV2` slots `13..18` (`cek_core_staged_msm_loop`, `cek_core_staged_pv11_seq_loop` including O(1) huge-`count` `dropList` short-circuit, `cek_core_staged_pv11_value_coin_loop`, `cek_core_staged_expmod_gcd`, `cek_core_staged_pv11_value_map_loop`, and `cek_core_semantic_memory_loop` on `Constr 1 []` markers for tags `29, 30, 33, 34`), `pcoreGroupV2` group `15` for nested `ReturnCaseConstant` (`arm == 41`), `psemanticItemFast` in `cek_core_builtin_budget`, and upgraded `cek_core_semantic_failure_roots` to 2 parameters (`[failure_script_hashes, computation_thread_policy_id]`) dispatching all 8 failure slots `0..7` (material `0`, classic staged `1`, `write_bits_loop` `2`, `staged_msm_loop` `3`, `staged_pv11_seq_loop` `4`, `staged_pv11_value_coin_loop` `5`, `staged_pv11_value_map_loop` `6`, `staged_expmod_gcd` `7`). Verified end-to-end on Trigger B (`120× G1` and `65× G2` MSM) through `cek_core_step_semantic_v1 -> builtin_roots -> semantic_result -> builtin_budget -> multi-hop msm_loop -> settle` within L1 ExUnits. |
| Validation-trace expiry & 3-field `StepDatum` (`thread_expiry_v1`, `case_v1`, `award_v1`, all 209 VT dispute-thread `.spend` validators) | `thread_expiry_v1.expires` unpacks `ThreadHeaderV1 { started_at, defender_vkh }` from field 0 of `StepDatum.data`, crashing at `award_v1` (`WinningValidationResolutionStateV1 = Constr 0 [I 1]`), while ~205 resolution/staging/CEK validators drop `ThreadHeaderV1` and omit `holder_releases_to_expiry`, letting an abandoned `ProverOnly` thread lock `thread_floor_lovelace` (82.4 ADA) permanently. | `case_v1` `Defend` writes a 3-field `StepDatum` carrying immutable `ThreadExpiryHeaderV1 { started_at, defender_vkh, thread_expiry_v1 }` in field 2 (pre-case opener threads `dispute_v1 -> source_v1` stay 2-field via `pcontinueValidationTraceOpenerFull`). `pwithVtSpendUnpacked` + `pcontinueValidationTraceUnpacked` unpack the 3-field `StepDatum` once per spend (recovering ~27–39 KB across 205 VT validators with zero re-unpack on `Continue`), preserve field 2 immutably across every dispute step, and wire `rTag == 0` expiry release (`pholderReleasesToExpiryUnpacked`) across all 209 VT dispute-thread `.spend` validators for both `Some` and `None` inner states with zero new script parameters; `thread_expiry_v1` reads `ThreadExpiryHeaderV1` from field 2, refunding the 82.4 ADA defender reserve from every stage including `ProverOnly` steps and `award_v1`. Verified by `Validators.FaultProofs.ValidationTraceExpiry` (all-209 sweep + 6-stage & `None`-state e2e refund + 4-family immutability tests) and `Testing.Differential`'s 3-field adapter. |
| `da_hash_preimage/step_01` oversized malformed leaf (`> 592 B`) & `> 32,768 B` declared field lengths | `da_hash_preimage/step_01` requires `committedLeafValue` inline twice in one tx (spend + `phas` redeemers), exceeding Cardano's 16,384 B `maxTxSize` for garbage leaves above ~8 KB, and accepts declared field lengths `> 32,768 B` in `pisCanonicalFieldLengths`. | Enforced declared field lengths `<= 32,768 B` (`Verdict 2: MalformedProofSource`), added `Midgard.Lib.Blake2bTrace.pblake2b256CompressBlocks` and `Midgard.FaultProof.Inclusion.pverifyMembershipByHashCarried`, and extended `da_hash_preimage/step_01` with Arm 1 (`OversizedLeafChunks`: 1-tx ref-input chunk concatenation for `592 B < len <= ~90 KB`) and Arm 2 (`OversizedLeafBlake2b`: resumable multi-hop streaming `Blake2b-256` self-loop for arbitrary-size malformed leaves). |
| `> 32,768 B` committed field preimages (`field_preimage_certificate`, `committed_field_shape`, `canonical_decodability`, `field_preimage_length_mismatch`) | `field_preimage_certificate` (`Carriage.hs`) and `pcertifiedTotal` (`FieldAccess.hs`) cap certified totals at `32,768 B`, making `committed_field_shape` Verdict 2 and oversized `field_preimage_length_mismatch` / `canonical_decodability` proofs dead code on L1. | Lifted the `32,768 B` cap in `Carriage.hs`, `FieldAccess.pcertifiedTotal`, and `FieldPreimageLengthMismatch.hs` while preserving `<= 32,768 B` inside `Views.pcertifiedView` for valid-field readers, and added Arm 1 (`ProveOversizedAccepted`) to `field_preimage_length_mismatch/step_02_accepted` plus Arm 3 (`ProveOversizedForced`) to `field_preimage_length_mismatch/step_02_forced` (resumable multi-hop `Blake2b-256` self-loops convicting arbitrary-size `> 32,768 B` accepted or forced committed preimages). |
| Round-3 single-party completeness upgrades (`min_fee`, `da_hash_preimage`, `resolved_output_non_canonical`, `input_set_uniqueness`, `withdrawn_*`, `double_withdraw`, `spend_input_signer_missing`, `protected_output_signer_missing`, `native_script_decoding`, `network_id`, `min_ada`, `invalid_range`, `transaction_output_non_canonical`, and all remaining single-party families) | Worst-case 9×32 KB Tier-3 `min_fee` txs required chunk reference inputs per field; `da_hash_preimage/step_01` accepted arbitrary `auxiliary_data_hash` (NIFP-05) and covered only `transactions_root` (NIFP-08 / malformed `OperatorVerdictV1`); large MPF proofs overflowed 1-hop `step_01_pre_state` / `step_02` routes; Direction-B scans crashed on non-canonical outputs or lacked compound-fault precedence paths across families. | Switched `min_fee` Tier-3 openings to O(1) `pcertifiedTotal` with zero chunk reference inputs (fitting all 9×32 KB fields in one L1 tx); closed NIFP-05 (`auxiliary_data_hash == blake2b_256(0xf6)`) and NIFP-08 / malformed `OperatorVerdictV1` shape via `da_hash_preimage/step_01` Arm 3 (`MalformedCountedRootLeaf` `subArm 0/1/2` across deposits, withdrawals, forced, transition trace, and event-to-step, with 16,384 B caps on deposits/withdrawals); added resumable `StageEvent` -> `StagedEventV1` -> `FinishStep` self-loops (`mpf_chunked_verify`) and `StructuredEvidence` / `PublishedChunkInclusion` carriage across deep-MPF families; added `input_set_uniqueness` `ForcedTxValid` Dir-A and `step_04` Arm 2 O(1) `ItemDistinct`; and aligned Direction-B non-canonical clean exits and compound-fault first-fault precedence across all 54 single-party families. |

## Open protocol observations

Inherited protocol / L1-completability findings preserved from the pre-port
design that require coordinated protocol + off-chain changes before any ABI
redesign.

### Protocol & core validators

- **Every `Deinit` is unreachable after genesis placement (retired to `perror`).**
  `hub_oracle` has only a `mint` handler with `else(_) { fail }`, and every
  reader requires the hub UTxO at `Script(hub_oracle)` (`utils.ak:211-232`), so
  once genesis places the hub UTxO at `Script(hub_oracle)` it can never be
  spent and its token never burned. The dead `Deinit`
  arms (constructor index 1) in `state_queue.mint`, `correction_lock.spend`,
  `fee_accounts.mint`, `active_operators.mint`, `registered_operators.mint`,
  `retired_operators.mint`, and `scheduler.mint` now reject directly via
  `perror` while preserving constructor index 1 so all subsequent redeemer
  indices and off-chain schemas remain unchanged.
- **The yield role token is trusted wherever it sits.** `state_queue.mint` and
  `availability_challenge.mint` authenticate yields only by the role token of
  `reference_script_auth_policy_id` without pinning the reference output's
  address; securing those UTxOs depends on locking them at an unspendable
  script or pinning yield hashes as parameters.
- **A strike does not look at the correction lock.** `scheduler.spend`'s
  skipped-operator arms can strike an operator while a removal holds the lock
  (documented as node policy in
  `docs/midgard/decisions/state-queue-append-fence-removal.md`).
- **Block and directory node stake credentials are not pinned.**
  `state_queue` commit (`validators/state-queue.ak:955`) and the operator
  directories (`lib/midgard/operator-directory.ak:299-313`,
  `registered-operators.ak:124-139`) pin only the payment credential, allowing
  a tx builder to attach a stake credential (no bond is lost; `fee_accounts`
  pins the full address).
- **Genesis placements not checked on chain:** `hub_oracle.mint`,
  `fraud_proof_catalogue.mint`, `scheduler.mint` `Init`, and `state_queue.mint`
  `InitV1` do not pin output addresses/datums on chain; deployment checks must
  verify genesis placement.
- **`witness.main` takes `target_policy` from its redeemer.**
  `validators/user-events/witness.ak:23-31` accepts a nonce token under any
  policy, allowing anyone to register or deregister another order's witness
  credential; closing this requires binding the tx-order policy as a parameter.
- **A tx-order refund output can overlap a history-retirement refund (resolved).**
  `tx_order_v1.spend` now reads the deposit and withdrawal history policies from
  the hub oracle (fields 7 and 8) and forbids both history observer withdrawals
  in `txInfoWdrl` (by C2, no deposit/withdrawal history or retirement operation
  can run without its observer withdrawal).
- **Dense forced orders (resolved).** With the preprod-testing Plutarch mint,
  the SDK's `bigValue` case (two 5,000-byte values, 992 assets each, one inline
  datum) executes well within the 13.2M memory / 8G CPU execution basis (only
  the output with a datum requires walking its assets). The SDK runs the applied
  `user_events/tx_order_v1.mint` via `eval_program_raw` with the planned
  carriage and checks both memory and CPU against `SCRIPT_BUDGET_BASIS`,
  replacing the manual linear estimate. Local evaluation of the complete L1
  transaction still accounts for final indices and other scripts.

### Classic fault-proof families

- **Two output-commitment decoders disagree at lengths `>= 2^64` (resolved).**
  `pdescriptorIsWellFormed` strictly bounds every integer field to
  `[-1, 2^64 - 1]` (including `totalLength <= 16_384` and
  `pisUint64 referenceScriptTotalLength`) and every byte string to `<= 57 B`,
  so `pdecodeCommitment` is unified with `pdecodeCanonicalSchema` (dropping
  `Cbor.Deserialise.pdecode`).
- **Negative `atLeast` thresholds (resolved).** Both L2 decoders
  (`uplc-evaluator/src/native_script.rs:40-43,197` and
  `validation-machine/native-script-frame.ts:141`) and
  `docs/spec/midgard-tx.md:472-476` strictly forbid negative `atLeast`
  thresholds, matching `native_script_scan_v1`.

### Validation-trace, CEK machine, and dispute game

- **Remaining valid L2 builtin bounds & off-chain notes:**
  - `bls12_381_finalVerify` (tag 70) beyond 20 leaves / depth 20 is now
    implemented via `cek_core_staged_bls_final_loop` (Group 16: multi-hop
    staged DAG folding with Fp12 pairing fallback).
  - **6d — Off-chain TS PV11 4.6 KB compaction trap (resolved):**
    Fixed in `demo/midgard-validation/src/cek-builtin.evaluate-direct-builtin.ts`:
    `builtinValueToDirectWitness` compacts PV11 results `> 9,215 B` to
    `SemanticConstantValue`, and `midgardCekDirectBuiltinFits` /
    `evaluateMidgardCekDirectBuiltin` compact PV11 results to
    `SemanticConstantValue` whenever `revealedArgs + revealedResult > 9,215`,
    matching on-chain `guardRevealedBudget` without any ABI change.
  - `cek_core_staged_write_bits_loop` allows valid L2 loops producing 50k–80k
    indices that require 500–1,300 sequential L1 hops, approaching
    `dispute_resolution_allowance_milliseconds` (6h).
- **`maxDisputeMoveFeeLovelace = 1_200_000` (1.2 ADA) cleared as non-blocking.**
  Across all VT validators (`Resolution.hs`, `GameValidators.hs`,
  `SemanticChain.hs`, `Expiry.hs`, `CaseValidators.hs`), `ThreadFee 1_200_000`
  only caps single-input self-funding from the thread reserve; whenever a heavy
  step's L1 min-fee exceeds 1.2 ADA (1.21–1.76 ADA), adding a wallet input
  drops the reserve withdrawal to 0 and pays the full fee from the wallet.
  Plutarch shrinks every 3-script VT bundle below Conway's 25,600 B tier-2
  reference-script fee cliff (saving 0.15–0.26 ADA/tx over Aiken).
- **`cek_context_finalize_observe.main` `Continue` path is genuinely
  unreachable** in both Aiken and Plutarch (Receive `purpose_kind == 3` is
  forbidden for Plutus V3; withdraw/observe uses `purpose_kind == 2`). Its
  Plutarch spend handler still wires `rTag == 0` expiry release via
  `pwithVtSpendUnpacked` so no dispute thread could ever lock its reserve there.

## Shape checks kept

| Validator | Check | Exploit if absent |
| --------- | ----- | ----------------- |
| `da_verifier.committee` | The attested commitment is constructor 0 with exactly six fields, its geometry constructor 0 with exactly three, every tranche descriptor constructor 0 with exactly six (first proof and continuations). | These bytes are hashed into the `da_commitment` the state queue stores. A challenge open reads the commitment back with a typed cast (`lib/midgard/availability-challenge-validation.ak:235`, `:266`); a deviant commitment could be committed but never challenged. |
| `da_verifier.committee` | Its own redeemer: each entry exactly `Constr 0 [B, B, proof]`, the first proof `CommitteeDaProof` (constructor 0, four fields), every later one `CommitteeContinuation` (constructor 0, three fields). | Strict off-chain decoder (`demo/midgard-sdk/src/availability-challenge-transactions.recover-da-availability-commitment-from-apply-tx.ts:107-127`): unsigned wrappers of another shape would prevent watchers from recovering commitments and building availability challenges. |
| `da_params_governor` (mint, spend) | The stored params datum is constructor 0 with exactly five fields. | Write-time check behind `S1`; readers and off-chain decoders rely on this exact shape. |
| `state_queue.mint` `InitV1` (`Midgard.Lib.LinkedList.pinit`) | The new root's datum is exactly `Element { Root { genesis state }, None }`. | Write-time invariant; every later reader reads the root by position. |
| `state_queue.spend` `RecordCompletedFraud` | The continued node is exactly the spent node with `proven_fraud: Some(proof)`: constructor, five fields, same link. | Prevents mutating header, time, commitment, challenge, or link while recording fraud. |
| `da_verifier.committee` | Each committee signature covers the serialized commitment followed by the inclusive commit upper bound as a Plutus integer. | An event-only header can be committed after its end time. The signed time bounds how long members retain unlanded data. |
| `state_queue_yields.commit` | Each new block is `Node { StateQueueNode }` with five fields, `None` challenge and fraud marker, and a `HeaderV1` of constructor 0 with 17 fields. The four source counts sum to the count of both trace maps. The node time is the last millisecond of a nonnegative slot under field 5 of the live protocol parameters (S7); the continued anchor is an `Element` of two fields. | The header is hashed into the block's name and read positionally by merge and fault proofs. |
| `state_queue_yields.merge` | The continued root is `Element { Root { state }, link }` with exact fields. | Write-time invariant for confirmed state root. |
| `state_queue_yields.{commit,merge,remove_fraudulent,remove_unavailable}` | The state queue's mint redeemer of their arm: exact fields and nested approaches/witnesses/credits (field 0 checked by `state_queue.mint` under `C3`). | Strict off-chain replica/follower decoders (`authenticated-state-queue-observation.correction-lock-witness.ts:85-88`, `projection.departed-headers.ts:113-120`); a deviant redeemer would break queue observation and released-header walks. |
| `state_queue_yields.{remove_fraudulent,remove_unavailable}` | The continued anchor is `Element` with exactly two fields, unchanged data, and `Some(bytes)` or `None` link. | Write-time invariant under the queue token. |
| `availability_challenge.spend`, `AdvanceTranche` | The carrier's publication is constructor 0 with 13 typed fields, well-formed frontier (`Constr 0 [I, B(32)]` peaks, 32-byte siblings); the continued thread is exact `Active` (9 fields) or `Receipt` (7 fields). | Advancing is permissionless; prevents stranding a published tranche behind an unreadable carrier/thread. |
| `availability_challenge.spend`, `DetachTerminal` | The written terminal is constructor 0 with ten fields, matching the spent terminal with `detached = True`. | Read positionally by close, timeout, and removal yields. |
| `operator_directory/{active,registered,retired}_operators` | Every written list element is `Element` (2 fields), `data` (1 field), `Some(bytes)` / `None` link, and exact node payload (`strikes`, `operator`, or `bond_unlock_time`). | Read positionally by scheduler, commit, removal yields, and bond recovery. |
| `availability_challenge_yields.open` | Exact 5-field record with canonically validated 6-field commitment (`S6`), 9-field `Active` tranche threads with `None` carrier, 10-field terminal with fieldless flags, and challenged node status `Some(Challenged{name})`. | First writes under availability tokens and queue token; read positionally by all subsequent yields. |
| `availability_challenge_yields.settle` | Exact 10-field terminal rewrite with updated index, 32-byte fold, fieldless timed-out flag, remaining lovelace, and spent detached constructor. | Read positionally by close, timeout, and removal yields. |
| `availability_challenge_yields.close` | Exact `Published{hash}` node write (element, node wrapper, five fields, status option, unchanged header). | `state_queue`'s `AvailabilityStatusUpdate` trusts this write; a deviant shape would stall merges. |
| Fraud-proof step skeleton (`Midgard.FaultProof.Thread`, `Midgard.FaultProof.ValidationTrace.Resolution`) | Written proof datum is exact `Constr 0 [prover]`; classic and VT-opener step datums are exact `StepDatum { B prover, Some(state) }`; VT dispute-thread step datums are exact 3-field `StepDatum { B prover, Some(state), ThreadExpiryHeaderV1 }` with immutable header preservation. | Read positionally by removal yields, subsequent steps, cancellations, and `thread_expiry_v1`. |
| `computation_thread.mint`, `Init` | First step datum is exact `Constr 0 [B prover, Constr 1 []]`. | Read positionally by step skeleton and cancellation. |
| `user_events/history.history` | Every written root, filler, order link, continued predecessor, and referenced retention `EventData` payload has exact constructor and field counts. | Read positionally by scheduler, retirement observer, retention validator, and fault proofs. |
| `user_events/tx_order_v1.mint` | Its own redeemer in full (`AuthenticateEvent`, `BurnEventNFT`, carriage entries) and the exact 5-field `Order` datum. | Strict off-chain sequencer decoder (`demo/mg-sequencer/src/forced-orders/carriage.ts:84-91`); a deviant redeemer would mark an order malformed and halt the commit horizon. |
| `user_events/history_retirement.retirement_observer` | Its own redeemer wherever Aiken checks raw shape (`Args`, segments, 5-field items, 3-field block witness, 6-field block proof, fork neighbour, `DirectPayout`, inline payload `None`). | Strict off-chain L1 follower decoder (`demo/midgard-l1-follower/src/events/derive-retirement.ts:96-99`); a failed decode would drop settlement reasons for withdrawn orders. |
| `correction_lock.spend` | Exact `Idle` (`Constr 0 []`) or `Locked { target, FraudProof | AvailabilityChallenge }`. | Read by constructor index and position by state queue and removal yields. |
| `fee_accounts` (mint, spend) | Exact 2-field `Element`, 1-field data wrapper, `Some`/`None` link, 1-int `NodeData`. | Read positionally by merge yield and fee account arms. |
| `scheduler.spend` | Exact `ActiveOperator { bytes, int }` or `NoActiveOperators`. | Read by commit yield and cast by active-operators validators. |
| `fraud_proofs/min_ada/step_02.main` | On self-loops (`output_script_hash == own_script_hash`), exact `step_02.State` cast. | Prevents routing an exiting `MinAdaTxScan` / `MinAdaTxAbsent` state back to `step_02` instead of `step_03`. |

Everywhere else no redeemer or datum shape check is made beyond reading the
fields used. A sweep of off-chain strict decoders (`Data.from` in Lucid
Evolution) confirmed no off-chain decoder reads spend/withdraw redeemers of the
remaining protocol or fault-proof validators.

## Profiles

`Midgard.Env` defines all 10 deployment profiles
(`default`, `mainnet`, `preprod-public`, `preprod-rehearsal`,
`preprod-testing`, `testnet`, `preprod-emulator-testing`,
`preprod-emulator-curated`, `local-devnet-testing`,
`local-devnet-dispute-testing`), exposed via `profileByName` and
`allProfileNames`.

Profile constants are generated into `src/Midgard/Env/Profiles.hs` directly from
`config/deployments/*.yaml` (checked by `demo/scripts/deployment-profiles.mjs`).
`Midgard.Env` derives all four pure-Plutarch pins (`phasValidatorHash`,
`pexcludesValidatorHash`, `mpfChunkedVerifyValidatorHash`, and
`userEventsWitnessScriptPrefix`) directly by compiling Plutarch's own `phas`,
`pexcludes`, `mpf_chunked_verify`, and `user_events/witness.main` (378 B,
byte-aligned before `B nonce` with the exact `\x00\x01` tail expected by
`TxOrder.pwitnessHash`). `midgard-export --print-pins` emits all four pins as
JSON for `config/deployments/plutarch-pins.json`.

`midgard-export` merges `blueprint-schema.json` (1,201 validators, 1,826
definitions) with the compiled scripts to emit a complete CIP-57 `plutus.json`
(`preamble`, `definitions`, and `validators[]` with `title`, `datum`,
`redeemer`, `parameters`, `compiledCode`, `hash`, and `size`).

## Completion & benchmark summary

All **595** active Midgard validators (**1,201** handlers) are registered in
`Midgard.Scripts`, exported with CIP-57 schemas by `midgard-export`, and
verified standalone by `midgard-tests` (`blueprintCompleteness` verifies a 1:1
bijection with `blueprint-schema.json`, `< 15,872 B` on every validator, and
PV11 Plutus V3 deserialisation):

- **Script sizes (`midgard-export`, pure-Plutarch 593-validator build):**
  - Historical baseline comparison (586 paired validators vs Aiken): **2,745,446 B**
    vs **5,282,859 B** (**51.97%**, saving **2,537,413 B**); **586 / 586**
    strictly smaller.
  - All 593 active validators (incl. 6 Wave-5 multi-step CEK loops and Group-16
    `cek_core_staged_bls_final_loop` at 9,815 B): **0** validators
    `>= 15,872 B` (largest: `cek_core_staged_pv11_value_coin_loop`,
    **13,515 B**).
- **Adversarial worst-case ExUnits & tx-size matrix (`AdversarialMatrix.Slice1..4`):**
  - All **54** fault-proof families (**266** adversarial worst-case rows
    spanning maximal field sizes, deep MPF trees, multi-hop streaming loops,
    compound Dir-B precedence, and staged CEK builtins): peak **48.7% CPU**,
    **51.0% MEM**, **87.6% TX size**, **0 failures** across **54,714**
    standalone Haskell tests.
- **Off-chain SDK CEK core wiring:** `demo/midgard-sdk/src/fraud-proof/contracts/cek-core-chain.ts`
  and `cek-core.ts` expose the unified 51-role, 17-group (incl. Group-16
  `cek_core_staged_bls_final_loop`), 19-semantic-slot, 2-parameter
  8-failure-slot CEK core chain.
- **Standalone validator, kernel, and captured-tx coverage:**
  - `midgard-tests` (**54,714** tests, 0 failures): 0 GHC warnings across
    `src/`, `app/`, and `tests/`, including the 54-family (266-row) adversarial
    ExUnits/tx-size matrix, Group-16 `cek_core_staged_bls_final_loop` E2E DAG
    folding and Fp12 fallback tests, universal all-209 VT expiry sweep, 6-stage
    & `None`-state 82.4 ADA refund and immutability tests, Trigger B end-to-end
    MSM, Wave-5 full reachability, full semantic/staged CEK failure coverage
    (`constrData` 37, `G1/G2_uncompress`, `G1/G2_hashToGroup`, O(1) nested list
    builtins, `dropList` huge `count`), `native_script_invalid` staged & Dir-B
    Plutus witness suites, oversized leaf / `> 32,768 B` preimage / Arm-3
    counted-root L1 completability suites, and 450 / 450 real emulator redeemer
    replays across 44 / 44 titles.
