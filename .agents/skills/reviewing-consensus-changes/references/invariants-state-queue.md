# State queue invariants

Modules are under `onchain/plutarch/src/Midgard/Validators/`, tests under
`onchain/plutarch/tests/Validators/`. Read the named module before relying on an
entry.

- **SQ1. `block_time` is the commit's inclusive upper validity bound.** The interval
  advances and ends no later than it. A block with L2 transactions ends exactly at
  it; an event-only block may end earlier. `block_slot` must name the same time.
  Every later arm carries `block_time` unchanged, and maturity and the fraud window
  run from it. `StateQueueYields/Commit.hs`
- **SQ2. A node's key is the hash of its serialised header.** Checked once, at
  commit, the only arm that mints a block NFT. Every arm that outputs a node keeps
  its NFT and header, so readers do not re-hash. An arm that rewrites a header breaks
  all of them. A header in a redeemer is not authenticated this way.
  `StateQueueYields/Commit.hs`
- **SQ3. An append continues the previous head exactly**: its hash, its UTxO root,
  and a `start_time` equal to its `end_time`. `StateQueueYields/Commit.hs`
- **SQ4. Merge takes a prefix of matured, available, unproven blocks.** Each merged
  block has no `proven_fraud`, is not under challenge, and is matured. For a short
  window after maturity only its producer may merge it; later anyone may. A block
  with withdrawals or forced transactions adds one entry to the history root in
  `ConfirmedState`; any other block leaves it alone. Non-zero fees are credited to
  each block's operator. The correction lock is idle. `StateQueueYields/Merge.hs`
- **SQ5. A slash names the operator of the block being removed.** For a descendant
  that is the descendant's own operator, taken from its header, while the fraud proof
  stays bound to the proven block. `StateQueueYields/Remove.hs`
- **SQ6. The prover reward is exact and paid once per bond.** Exactly one output pays
  the prover's plain address, in ADA only, with no datum or script. An
  already-slashed or exempt removal pays none. The removal does not need the
  prover's signature. `StateQueueYields/Remove.hs`, `onchain/plutarch/src/Midgard/Lib/OperatorDirectory.hs`
- **SQ7. A fraud-proof token can never be spent.** Proving fraud mints exactly one
  and burns exactly one computation-thread token. `FraudProof.hs`
- **SQ8. `proven_fraud` is written once and stops progress.** It is set from `None`
  with a proof minted or referenced for the same header. A node that carries it can
  be neither appended to nor merged. `StateQueue.hs`, `StateQueueYields/Commit.hs`,
  `StateQueueYields/Merge.hs`
- **SQ9. A redeemer of another script is looked up under that script's real
  purpose.** `CommitBlockHeader` is a mint redeemer. No test would catch a wrong
  purpose, so read this one.
- **SQ10. No state-queue output carries a reference script**, at creation or in any
  continuing arm. A node with a script would make fraud unprovable. A new arm must
  check it too. `StateQueue.hs` and all of `StateQueueYields/`
- **SQ11. Node lovelace is free; header width is bounded.** Do not add an ADA floor:
  a later, larger datum may need a top-up. A new header field needs a width bound at
  commit, or an operator can make the node too large to handle.
  `StateQueueYields/Commit.hs`
- **SQ12. Appending requires an idle correction lock** and reads neither the root nor
  the head, so commits and merges can land together.
  [Decision](../../../../docs/midgard/decisions/state-queue-append-fence-removal.md),
  `StateQueueYields/Commit.hs`
- **SQ13. Descendants of a validation-trace conviction are removed without a slash.**
  For category `00000006` the exemption is mandatory for descendants, unless their
  operator was already slashed. Every other category refuses it, and the convicted
  block itself is never exempt. A new slashing arm must say which removals it admits
  and which directory it matches. `StateQueueYields/Remove.hs`,
  `onchain/plutarch/src/Midgard/Lib/OperatorDirectory.hs`

What has gone wrong here: a check present in one arm and missing from its sibling, a
consensus check deleted inside an off-chain change, one validator trusting another's
redeemer with no equality on the other side, and an on-chain rule tested only off
chain.
