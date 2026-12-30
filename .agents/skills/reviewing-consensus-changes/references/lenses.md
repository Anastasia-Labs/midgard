# Review lenses

A finding needs four things: a **source** an outsider controls (a redeemer, a datum, an
extra output, a transaction order, a committed block, prover bytes), a **trace** from it
with `path:line` at each step, an **outcome that matters**, and the reason **nothing
earlier refuses it**. Without all four, drop it. An excess finding (lens 14) needs only
the lines to delete and why.

## Not findings

- A validator that does not re-check its own deployment parameters.
- "`tx_id` should hash `witness_set_hash`". They are separate commitments by design. Ask
  instead whether the witness-set hash a proof reads is tied to the block (lens 5).
- "Consider more validation" with no input that gets through.
- A failure only we could cause, or whose whole cost is a fee, a rebuilt transaction or a
  repeated read.
- A request for a journal, stored record, alert or metric where reading the chain again
  gives the answer.
- "This is complex", a cost concern with no measurement, or style.

## The lenses

1. **Parameters are trusted, data is not.** An on-chain check that fails only for a
   dishonestly deployed script is itself the defect; the SDK checks parameters once, in
   `applyBlueprintParams`. A datum, redeemer or reference-input field that looks like
   configuration is outside input and must be authenticated.
2. **Scripts that always succeed.** A Plutus V3 validator applied to too few parameters
   is a function value, which the ledger reads as success. Does every deployed script go
   through `applyBlueprintParams`? Can any arm succeed without looking at the transaction:
   an `else`, a wildcard redeemer, an early exit? A script that delegates to a zero
   withdrawal must do the whole handshake in
   [withdraw-zero-yielding.md](../../../../docs/agents/withdraw-zero-yielding.md); skip
   one step and the delegate can be any script.
3. **What a decoder accepts** that the protocol does not: extra fields, trailing items, an
   unexpected constructor, `punsafeCoerce`. Can an outsider write bytes that make an
   honest party's transaction fail to decode? Where the protocol must judge malformed
   input, is there an arm for it?
4. **Value conservation.** Where does the whole value of each spent input go, and what
   pins each destination? "At least" where the protocol means "exactly" is a finding when
   the surplus can be redirected. Can an output carry extra tokens, a datum or a reference
   script? Can a mint use another name or amount, or a burn be skipped?
5. **Tied to the block, not just hashed correctly.** Bytes that hash to a value the prover
   also supplied prove nothing. For every byte string a step reads, find where it is
   compared with a commitment the block authenticated, and whether later steps carry that
   commitment or a hash the prover can choose.
6. **Fault-proof scripts are published reference scripts**, every one, whatever its size.
   An older inline attachment is not a precedent.
7. **Both directions.** Each changed arm has a transaction it accepts and one refused at
   that arm. A fault proof succeeds against a real fault and is refused against an honest
   block, both on the real deployment path.
8. **Checks that cannot fail**: a filter that selects no tests, a condition every
   production caller satisfies, an expected value taken from the thing under test, a fix
   applied to one copy and not its twin. For each new test, name the change that would
   turn it red.
9. **Execution and size limits.** Does work grow with something an outsider chooses? Was
   the largest supported shape measured against the
   [execution basis](../../../../docs/spec/protocol-decisions.md#execution-basis), and
   does the transaction fit 16,384 bytes with every witness and datum? CI checks only that
   each validator can be published; only emulator tests measure execution cost.
10. **TypeScript and Plutarch agree.** The watcher decides from one codec and the chain
    from the other, so an input only one accepts is a false accusation or a missed fault.
    Regenerating golden files makes both green and proves nothing. Known and open:
    malformed native reference scripts (#633), and an output the challenger's codec
    refuses, which hides other faults in the same transaction (#635).
11. **Ledger facts, not builder habits.** The ledger sorts inputs and reference inputs by
    output reference, so an index computed from part of the set names the wrong UTxO. Is
    an element found by a redeemer index authenticated afterwards? The emulator enforces
    only the rules its version implements.
12. **Replaced paths keep every check.** List each check the old path made and where the
    new one makes it, or why it is unnecessary. Include the rare exits: timeout, cancel,
    removal, reclaim. An off-chain change that deletes an on-chain check is a consensus
    change.
13. **One successor per step.** The challenger wins a dispute by showing that its own
    successor is valid; nothing checks that the operator's was wrong. So a step accepts
    exactly one successor for a given state. What fixes each witness field that reaches
    the successor: the previous state, or equality with an authenticated commitment? A
    range check does not, and a check in a later step is too late. Is the step forced to
    take the next item or branch, or may it take any valid one? Accepting "any purpose
    below the bound" let a challenger remove an honest block.
14. **Excess.** Does each guard, retry, stored record, status or setting pass
    [the test](../../../../docs/agents/production-l2.md)? Does a check repeat one the
    ledger, a validator, a type or an earlier step makes? Could an existing module have
    absorbed the change?
