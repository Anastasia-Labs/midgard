# Script budgets and Van Rossem fit

Neither execution cost nor Van Rossem fit is committed as a reading. Execution
costs are held to ceilings, and fit is checked as each transaction is
submitted, so a change that makes a script cheaper or smaller needs no edit
here.

## Script budgets

`demo/midgard-core/src/script-budgets.json` holds execution-unit budget
ceilings read by production planners through `scriptBudget()` (the native-script
scan planner and the tx-order mint estimator). Because changing an entry moves a
production cost estimate, run the consumer's tests in the same change [review].

Plutarch validator publication sizes are enforced against the L1 publication
limit on every pull request [ci: Midgard Node CI/Hold every compiled validator to the L1 publication limit],
and Plutarch validator tests run in [ci: Plutarch CI/Build and run Plutarch tests].

## Van Rossem fit has no ledger

There are no fit ledgers. Every transaction a fault-proof emulator test submits
is held to the Van Rossem limits (16,384 signed bytes, 16.5M memory, 10G CPU)
at submission, and a publication (zero execution units) to the 15,872-byte
publication target, by the suite's submit guard
(`demo/midgard-fault-proofs/tests/support/emulator/van-rossem-submit-guard.ts`,
limits in `demo/midgard-fault-proofs/src/proof-fit/van-rossem.ts`). A
transaction over a limit fails the test that submitted it, naming the axis and
the negative margin. There is nothing to regenerate.
