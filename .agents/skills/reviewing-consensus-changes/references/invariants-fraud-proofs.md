# Fraud-proof invariants

Plutarch modules are under `onchain/plutarch/src/Midgard/`.

- **FP1. Every script gets exactly its declared parameters**, through
  `applyBlueprintParams` in
  `demo/midgard-sdk/src/fraud-proof/contracts/blueprint.ts`. Code that deploys
  `compiledCode` directly never reaches that check, so look for it.
- **FP2. A validator does not check its own parameters.** The SDK does, once. A new
  on-chain check that only inspects a parameter is a finding against the change.
- **FP3. Fault-proof scripts run as published reference scripts.**
  `requireWitnessReferenceScriptUtxo`
  (`demo/midgard-fault-proofs/src/witness-reference-scripts.ts`) and
  `requireLinearFaultReferenceScript`
  (`demo/midgard-fault-proofs/src/linear-fault-family.ts`) refuse a missing one.
  There is no inline fallback.
- **FP4. Consensus code is built only in the pinned Nix shell**, and delegated script
  hashes match `config/deployments/plutarch-pins.json`.
- **FP5. Opening a witness field compares the witness-set hash with the anchored
  one.** The transaction id does not cover the witness set. `FaultProof/FieldOpening.hs`
- **FP6. "Malformed", "not native" and "empty" scripts are decided in one shared
  engine**, so no input is both unprovable as a fault and unprovable as valid. A
  family with its own header parser is the usual hole.
  `FaultProof/NativeScriptDecoding.hs`
- **FP7. A prover-supplied chunk is checked against the item's commitment at every
  stage.** Checking only at some stages admits a forged chunk or leaves an honest
  proof impossible to submit. `FaultProof/WitnessScriptDecoding.hs`,
  `FaultProof/OutputReferenceScriptDecoding.hs`
- **FP8. A forced transaction's source commitment does not include the operator's
  verdict.** `FaultProof/Inclusion.hs`
- **FP9. The Plutarch and TypeScript decoders accept the same bytes.** Open: #633 and
  #635 (lens 10).

What has gone wrong here: a fix applied to one family and not to its twins, a
parameter change the builders did not follow, a new path that dropped a check, and a
decoder that drifted from its twin.
