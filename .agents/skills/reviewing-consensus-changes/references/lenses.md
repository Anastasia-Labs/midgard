# Review lenses

A finding needs four things: a **source** an outsider controls (a redeemer, a
datum, an extra output, a transaction order, a committed block, prover bytes), a
**trace** from it with `path:line` at each step, an **outcome that matters**, and
the reason **nothing earlier refuses it**. Without all four, drop it. Two real
findings beat twelve speculative ones. An excess finding (lens 14) needs only the
lines to delete and why.

## Not findings

- A validator that does not re-check its own deployment parameters.
- "`tx_id` should hash `witness_set_hash`". They are separate commitments by
  design. Ask instead whether the witness-set hash a proof reads is tied to the
  block (lens 5).
- "Consider more validation" with no input that gets through.
- A failure only we could cause, or whose whole cost is a fee, a rebuilt
  transaction or a repeated read. Our own transaction landing script-invalid is
  the usual example: the node refuses it first.
- A request for a journal, stored record, alert, metric or status where reading
  the chain again gives the answer.
- "This is complex and could have bugs", or a cost concern with no measurement.
- Style, names or comments, unless a comment states a rule the code breaks.

## The lenses

### 1. Parameters are trusted, data is not

An on-chain check that can fail only for a dishonestly deployed script is itself
the defect; the SDK checks parameters once, where it applies them
(`applyBlueprintParams`). But a datum, redeemer or reference-input field that looks
like configuration is outside input and must be authenticated.

### 2. Scripts that always succeed

A Plutus V3 validator applied to too few parameters becomes a function value, and
the ledger reads that as success. Does every deployed script go through
`applyBlueprintParams`, or a loader that refuses declared parameters? Can any arm
succeed without looking at the transaction: an `else`, a wildcard redeemer, an
early exit? A script that delegates to a zero withdrawal must perform the whole
handshake in
[withdraw-zero-yielding.md](../../../../docs/agents/withdraw-zero-yielding.md);
skip one step and the delegate can be any script.

### 3. What a decoder accepts

For each datum, redeemer and prover-supplied `Data`: what does the decoder accept
that the protocol does not? Look for extra fields, trailing items, an unexpected
constructor and `punsafeCoerce`. Can an outsider write bytes that make an honest
party's transaction fail to decode? Where the protocol must judge malformed input
rather than refuse it, is there an arm for it?

### 4. Value conservation

For each input a validator lets someone spend, where does its whole value go, and
what pins each destination? "At least" where the protocol means "exactly" is a
finding when the surplus can be redirected. Can an accepted output also carry extra
tokens, a datum or a reference script? Can a mint use another name or amount, or a
burn be skipped? An exact fee needs a builder without a Lucid change output
(`demo/midgard-sdk/src/operator-lifecycle/exact-fee.ts`).

### 5. Tied to the block, not just hashed correctly

Bytes that hash to a value the prover also supplied prove nothing. For every byte
string a step reads, find where it is compared with a commitment the block
authenticated. A certificate chosen by token name, without comparing its field hash
with the anchored one, accepts a fabricated witness set. Does each later step carry
the authenticated commitment forward, or a hash the prover can choose?

### 6. Fault-proof scripts are published reference scripts

Every fault-proof step and its supporting script runs from a published reference
script, whatever its size, through `requireWitnessReferenceScriptUtxo` or
`requireLinearFaultReferenceScript`. An older inline attachment is not a precedent.

### 7. Both directions

Each changed arm needs a transaction that is accepted and one that is refused at
that arm. A refusal that fails earlier keeps passing after the arm is deleted. For a
fault proof: it succeeds against a real fault, and the same flow against an honest
block is refused. Both use the real deployment path.

### 8. Checks that cannot fail

Look for a filter that selects no tests, a refusal test with no accepted twin, a
condition every production caller satisfies, an expected value taken from the thing
under test, and a fix applied to one copy while its twin keeps the bug. For each new
test, name the change that would turn it red.

### 9. Execution and size limits

Does the change add work that grows with something an outsider chooses: inputs,
items, bytes, list length? Was the largest supported shape measured against the
limit in the
[execution basis](../../../../docs/spec/protocol-decisions.md#execution-basis)? Does
the transaction still fit 16,384 bytes with every witness and datum? CI checks only
that each compiled validator can be published. Nothing checks execution cost
automatically outside the emulator tests that build that transaction.

### 10. TypeScript and Plutarch agree

The watcher decides from the TypeScript codec and the chain from the Plutarch one, so
any input only one side accepts is a false accusation or a missed fault. Did the
change edit one side only? If golden files changed, which source change explains
each vector? Regenerating makes both sides green together and proves nothing. Two
disagreements are known and open: malformed native reference scripts (#633), and an
output the challenger's codec refuses, which hides other faults in the same
transaction (#635).

### 11. Ledger facts, not builder habits

Does the change assume an order, uniqueness or absence that only our builder
produces? The ledger sorts inputs and reference inputs by output reference, so an
index computed from part of the set names the wrong UTxO. Is an element looked up by
a redeemer index authenticated afterwards? The emulator enforces only the rules its
version implements.

### 12. Replaced paths keep every check

When a path is replaced, list each check the old one made and where the new one makes
it, or what makes it unnecessary. Check the rare exits too: timeout, cancel, removal,
reclaim. An off-chain change that deletes an on-chain check is still a consensus
change. The reverse also holds: delete a check that can no longer fail.

### 13. One successor per step

A dispute narrows to one step, and the challenger wins by showing that its own
successor is valid; nothing then checks that the operator's was wrong. So every step
must accept exactly one successor for a given state. For each witness field that
reaches the successor, directly or through a hash, what fixes it: the previous state,
or equality with an authenticated commitment? A range or well-formedness check does
not, and a check in a later step comes too late. Where a step picks an item, purpose
or branch, is it forced to take the next one, or may it take any valid one? Can two
arms both succeed from one state? Accepting "any purpose below the bound" instead of
"the next purpose" let a challenger remove an honest block.

### 14. Excess

Does each guard, retry, hold, stored record, status, alert or setting pass
[the test](../../../../docs/agents/production-l2.md)? Does a check repeat one the
ledger, a validator, a type or an earlier step makes? Could an existing module have
absorbed the change? Does one general rule replace several cases? Growth without a
named reason is a finding.
