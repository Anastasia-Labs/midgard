# Transaction finalization

Complete every Cardano L1 transaction with
`.complete({ localUPLCEval: true })`. This applies to the Lucid Evolution L1
builder; Lucid Midgard's L2 completion has its own API.

## Validity windows

Do not set `validFrom` to the current wall-clock time, `lucid.currentSlot()` or
a slot derived from the Ogmios tip. The node that validates a submission can
lag all three, and the transaction then fails with `OutsideValidityInterval`.

- Set `validFrom` at least 30 seconds before the current time, and prefer 60
  seconds on production and end-to-end paths.
- When a protocol rule sets a later lower bound, use
  `max(protocolLowerBound, currentTime - backoff)`. Never go below a bound a
  contract requires, such as a scheduler shift boundary.
- Recompute `validTo` from the chosen `validFrom`, so the range stays within
  the maximum.
- When a submit error returns the node's own slot (`data.currentSlot`), wait
  against that slot rather than a local estimate of the tip.

## Outputs the next transaction needs

A transaction can be confirmed before the provider returns its outputs. When
the next step spends or references them, pass their `requiredOutputIndexes` to
the submission helper, which polls for exactly those outputs with a bounded
retry. A fixed sleep is not a readiness check. Name only the outputs the next
step needs: another recipient may already have spent theirs. If the helper times
out after confirmation, look at what that transaction did before building it
again.
