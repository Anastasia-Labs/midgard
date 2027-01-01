# Terms and decisions

Read the relevant terms in [CONTEXT.md](../../CONTEXT.md) before changing
protocol terminology or architecture, and use its names.

Decisions are in [docs/midgard/decisions](../midgard/decisions/) and, for fault
proofs, [docs/fault-proofs/decisions](../fault-proofs/decisions/README.md). Put
a new one in the directory for its concern: context, decision, consequences,
status, and links to the implementation or specification. Exact format rules
belong in the [component specifications](../spec/README.md).

When a decision changes, overwrite its record in place so that it states only
the current decision. Do not keep the old one beside it or mark it superseded;
Git has the history. When a change you are making contradicts a recorded
decision, name the decision and get it changed first.
