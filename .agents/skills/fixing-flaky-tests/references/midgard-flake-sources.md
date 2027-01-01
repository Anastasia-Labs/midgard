# Where Midgard flakes come from

## Time

- **`validity start or end too far in the past`, in some orders only.** A Lucid
  instance takes its earliest time from the emulator when it is created, so one created
  later cannot express an earlier time. Create every instance before advancing the
  clock, or limit the lower bound to the instance's `zeroSlot`, as
  `exitValidityWindow` does in
  `demo/mg-sequencer/src/transactions/operators/exit.resolve-operator-script-refs-program.ts`.
- **A deadline check that fails on a slow run.** The emulator's clock starts at the real
  time and then moves only when the test moves it. Use `emulator.now()`, never
  `Date.now()`. A devnet test waits for the ledger tip, not for real time to pass.
- **The wrong one of two timers fires first under load.** Pass the clock in and drive it
  from the test, and decide by state rather than by which timer won.

## Postgres on 5433

Rows vanish, `created by a different node schema`, or `DROP DATABASE` is refused: two
raw runs in one checkout, or two that set the same `MIDGARD_TEST_DATABASE_PREFIX`,
share databases. Run through `contrib test`, which gives each run its own.

## Machine

- **`EvaluatorError: unreachable` late in a large emulator file** is the evaluator out
  of memory, not a script refusal. That memory is outside the JavaScript heap, so a
  larger heap does not help. Run fewer files at once or split the file.
- **A timeout, or `Timeout calling onTaskUpdate`, that follows load.** Something else is
  using the processors. Check `uptime`, and compare the real cost with the limit.
- **`EADDRINUSE`, or a reply from a service the test never started.** Bind port 0 and
  read the port. Do not pick a free port first and bind it later.

## Files running side by side

A file that passes alone and fails in the full run shares something: a fixed port, a
temporary path, a database it chose itself. Give each worker its own. Running with one
worker shows the cause but does not fix it.
