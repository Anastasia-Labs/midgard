# Agent documentation

Guidance that is important but not needed in every task. Open only the page
that matches the work.

- [contrib.md](contrib.md): the commands for focused tests, builds, mutation
  checks, generated files and worktrees.
- [verification.md](verification.md): the checks to run for each kind of change.
- [production-l2.md](production-l2.md): what production-grade means here, and
  the test a guard, retry, record or setting has to pass.
- [state-reset.md](state-reset.md): wiping stores and redeploying.
- [contracts.md](contracts.md): deployment parameters and the scenarios a
  contract change needs.
- [withdraw-zero-yielding.md](withdraw-zero-yielding.md): a spending validator
  that delegates work to a rewarding validator in the same transaction.
- [transaction-finalization.md](transaction-finalization.md): completing,
  timing and submitting L1 transactions.
- [lint-rules.md](lint-rules.md): the local ESLint plugin and its baseline.
- [component-configuration.md](component-configuration.md): how each service
  loads `config.yaml` and its wallet keys.
- [domain.md](domain.md): where terms and decisions are written down.

Rules for one directory belong in the nearest `AGENTS.md`. Add a page here only
for repeated guidance that the code, a tool or an existing skill cannot give.
