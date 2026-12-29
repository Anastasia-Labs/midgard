# What a family touches

The template is `mintItemNonCanonical`. "Typecheck" means the package stops compiling
when the category is missing. "Checklist" means `family-checklist.mjs` reports it.
Nothing but a reader notices the rest.

## Plutarch (`onchain/plutarch`)

- `src/Midgard/FaultProof/<Module>.hs` and `src/Midgard/Validators/FaultProofs/<Module>.hs`
- `tests/Validators/FaultProofs/<Module>.hs`
- `app/Main.hs`, `blueprint-schema.json` (checklist) and `midgard-plutarch.cabal`

## Core (`demo/midgard-core/src/deployment-manifest-identity/`)

- `members/<kebab>.ts`, spread into `members.data.ts`: each contract's family, purpose,
  reference role and token, title and `familyPaths`. The first path is where the SDK
  finds the validator. (checklist)
- `catalogue-roles.protocol-categories.ts`: the category at the end of the order, and an
  unused ID of eight hex digits. IDs have gaps, so do not work one out from the position.
  (checklist)
- `catalogue-roles.deployment-manifest-contract-names.ts`: the contract names, in the
  order they are deployed. (checklist)

Reference-script tables and the first contract of each category are derived from the
members.

## SDK (`demo/midgard-sdk`)

- `src/common.fraud-proofs.ts`: `FraudProofs`. (typecheck)
- `src/fraud-proof/contracts/families/<kebab>.ts`: `build<Name>Chain`, with titles from
  `deploymentValidatorTitle`. (checklist)
- `src/fraud-proof/contracts/build.ts`, `index.ts` and `types.ts`. (`build.ts`: typecheck
  and checklist)

## Node (`demo/mg-sequencer`)

- `tests/helpers/always-succeeds.make-always-succeeds-service.ts`, the contracts that
  tests use when they do not need the real ones. (typecheck)
- `src/services/midgard-contracts.midgard-contracts-from-deployment-manifest.ts`.
  (typecheck)

## Data availability committee (`demo/da-committee-node`)

- `tests/helpers/deployment-fixture.ts`. (typecheck)

## Fault proofs (`demo/midgard-fault-proofs`)

- `src/<kebab>/` and its export in `src/index.ts`.
- The definition: `spec(category, stepCount)` in `src/workflow/linear-family-spec.ts` for
  a linear family, or a `defineFamily` definition for a cursor family. Take witness
  roles from the shared sets in `src/workflow/family-definition.ts`.
- `src/runtime.build-one-category-fault-proof-contracts.ts`. (typecheck)
- `src/runtime.category-label.ts`, only when the label is not the category name in kebab
  case.
- `src/workflow/classification.fraud-proof-classification-rules.ts`, in catalogue order.
  The module throws when it loads if the order is wrong. (checklist)
- `src/workflow/complete-replay.create-complete-canonical-replay-union.ts`: a
  `completeReplayer` entry.
- `src/workflow/family-application-registry.family-application-registry.ts`:
  `FAMILY_APPLICATION_REGISTRY`. (typecheck, checklist)
- `tests/support/emulator/contracts.build-minimal-fault-proof-contracts.ts`: the
  `real<Name>` flag.
- `tests/support/emulator/validators.make-always-succeeds-fault-proof-contracts.ts`.
  (typecheck)
- `tests/<kebab>-lifecycle.test.ts` and helpers in `tests/support/`. Cancel tests use
  `submitFamilyCancel` from `tests/support/linear-fault-cancel.ts`. (checklist, by file
  name only)

## Watcher (`demo/mg-challenger`)

Nothing. Its tables are derived from core and from the family registry.

## Devnet journeys (`demo/midgard-node-tools/devnet/watcher-journeys`)

- `catalogue.ts`: `JOURNEY_FIXTURE_OWNERS`. (typecheck)
- `committee-acceptance.test.ts`: `COMMITTEE_ACCEPTANCE`, what an honest committee says
  about the faulty payload. (typecheck)
- The fixture, in the file that matches the owner: `transaction-fixtures.ts`,
  `script-fixtures.ts` or `history-fixtures.ts`.

## Documents

- The status documents named in `docs/fault-proofs/README.md`. (the row in
  `catalogue-status.md`: checklist)
- `docs/fault-proofs/family-reference.md`.
- `docs/spec/midgard-tx.md` and `technical-spec/5-ledger-rules/` when the family changes
  what a ledger rule says.
