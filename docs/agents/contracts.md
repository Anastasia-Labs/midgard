# Contract changes and deployment parameters

Read this before changing a validator, applying deployment parameters, or
editing the builders and fixtures that deploy them.

- **On-chain code trusts its parameters.** A validator never re-checks the
  width, count or range of a deployment parameter. Check those facts off chain,
  where the parameter is applied. Fault-proof parameters are applied through
  `applyBlueprintParams` in
  `demo/midgard-sdk/src/fraud-proof/contracts/blueprint.ts`, which checks arity
  and schema shape; a parameter applied any other way is unchecked.
- **Cover the validator you changed in both directions.** Its emulator
  scenarios show one valid transaction accepted and a refusal for each rule you
  added or changed, against the deployed, parameterised script.
- **Change every consumer together.** When a parameter is added, removed,
  reordered or retyped, update every off-chain builder, deployment fixture and
  emulator scenario in the same change.

Build and test inside `nix develop ./onchain/plutarch`. Export the blueprint
with `pnpm --dir demo deployment:build <profile>`.
