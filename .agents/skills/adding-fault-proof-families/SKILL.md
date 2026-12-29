---
name: adding-fault-proof-families
description: Add a fault-proof (fraud-proof) family or catalogue category to Midgard, finish a partly registered one, or give a RejectionReason a family that proves it. Covers the Plutarch step validators, catalogue and deployment identity, SDK contracts, family registry, emulator tests, and watcher and devnet journey wiring.
---

# Adding fault-proof families

A family is one catalogue category from end to end. Its pieces live in about ten
packages, and most missing ones still typecheck. Let the checklist find them:

```bash
node .agents/skills/adding-fault-proof-families/scripts/family-checklist.mjs <category>
```

Exit 1 lists the missing pieces and names each file. Exit 2 means it could not read a
source file. It checks that the pieces exist, not that they are right.

Read [contracts.md](../../../docs/agents/contracts.md),
[decision 0002](../../../docs/fault-proofs/decisions/0002-bounded-proof-threads.md) and
the section "Fault-proof workflow assembly" of [CONTEXT.md](../../../CONTEXT.md) first.

## Does it need a new family?

- **Yes** when the fault has its own evidence, its own deciding check or its own
  resumable state.
- **No** when an existing family already proves the check behind a rejection reason.
  Extend that family's rule and scan, and skip steps 2 to 4. The witness-script reasons
  all share `witnessScriptDecoding`, for example.
- **Finish it** when the category is registered and pieces are missing. Run the
  checklist and fill the gaps.

Stop and ask the owner before you:

- reorder, renumber or remove a category, because deployment identity and token names
  come from the order and the IDs;
- add a second family for the same reason and source kind;
- add a `RejectionReason` constructor, because it changes the committed forced-leaf
  format;
- add a `FamilyApplicationRequirement` value.

## Rules

- **It fits the real transaction limits.** Emulator tests run at the live limits and
  refuse a transaction that is over. Split the family into more steps. Never raise a
  limit.
- **Reference scripts only.** Every validator has a reference role and token, and the
  adapter calls `requireReferenceOnlyScriptWitnesses` on every transaction it builds.
- **Validators trust their deployment parameters.** Do not check a parameter again on
  chain. Apply parameters only with `applyBlueprintParams`. A validator with too few
  parameters applied accepts everything, and this function refuses that.
- **One-sided where possible.** Prefer a proof that needs no answer from the accused
  operator.

## Steps

Use the newest family of the same shape as a template, and find everything it touches:

```bash
git grep -l -e mintItemNonCanonical -e MintItemNonCanonical \
  -e mint-item-non-canonical -e mint_item_non_canonical -- demo onchain docs
```

[references/touch-points.md](references/touch-points.md) lists the files of each package.

1. **Choose the shape**: linear (a fixed chain of steps), cursor (a walk that resumes)
   or bespoke. Read
   [workflow-family-assembly.md](../../../docs/fault-proofs/workflow-family-assembly.md)
   and the nearest family in
   [family-reference.md](../../../docs/fault-proofs/family-reference.md).
2. **Write the Plutarch** rule and validators with their tests, then register them in
   the exporter, the blueprint schema and the cabal file.
3. **Register the identity in core**: one member file, and the category at the end of
   the order with an unused ID. SDK, node and watcher tables follow from it.
4. **Build the SDK contract chain.**
5. **Wire the node**: the manifest loader and the test contracts.
6. **Write the fault-proofs family**: scan, replay, steps, workflow, classification rule
   and registry record. Cancel through `buildLinearFaultCancel`.
7. **Prove it in the emulator, in both directions.** The real fault is proven through to
   removal of the block: an invalid transaction that was accepted and, where the reason
   applies, a valid forced transaction that was rejected. An honest block, and
   evidence swapped for other evidence, are refused by the validator itself (`expectOnchainRefusal`). Cover cancel, resume, and
   the largest input the protocol allows.
8. **Wire the devnet journey.**
9. **Update the documents** that the maintenance rule in
   [docs/fault-proofs/README.md](../../../docs/fault-proofs/README.md) names, and add a
   section to `family-reference.md`.
10. **Run the checks** until the checklist exits 0.

## Checks

```bash
node .agents/skills/adding-fault-proof-families/scripts/family-checklist.mjs <category>
nix develop ./onchain/plutarch --command bash -c \
  'cd onchain/plutarch && cabal build all && cabal test midgard-tests --test-option=-p --test-option="<pattern>"'
node scripts/contrib.mjs test --package midgard-fault-proofs --changed HEAD
node scripts/contrib.mjs test --package midgard-core --file tests/deployment-manifest-identity.test.ts
node scripts/contrib.mjs test --package midgard-sdk --file tests/fraud-proof-catalogue-registration.test.ts
node scripts/contrib.mjs test --package mg-sequencer --file tests/deployment-members.test.ts
node scripts/contrib.mjs test --package da-committee-node --file tests/deployment-fixture.test.ts
```

Typecheck the packages you changed too: a category missing from most tables is a type
error. Do not run the whole fault-proofs suite while you iterate.
