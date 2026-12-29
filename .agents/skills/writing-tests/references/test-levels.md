# Running each level

Commands run from the repository root. `contrib test` prepares builds, the blueprint,
native programs and Postgres by itself; see
[contrib.md](../../../../docs/agents/contrib.md).

## 1. Plutarch unit

```bash
nix develop ./onchain/plutarch --command bash -c \
  'cd onchain/plutarch && cabal test midgard-tests --test-option=-p --test-option="<pattern>"'
```

Check that the summary reports more than zero tests. It does not prove that the
off-chain builder makes a transaction the validator accepts.

## 2. TypeScript unit

```bash
node scripts/contrib.mjs test --package <package> --file tests/<file>.test.ts --name "<name>"
```

Put pure logic in the package that owns it. In `demo/mg-sequencer` every run also
pays for database setup and a native build.

## 3. Golden vectors

```bash
pnpm --dir demo/<package> run fixtures:<channel>:check
```

Add the vector to the channel's source, run the generator, and commit the output.
Never edit a generated file by hand. Regenerating makes both sides agree, so explain
each vector that moved. The channels are listed by
`node scripts/contrib.mjs artifacts list`.

## 4. Emulator

```bash
node scripts/contrib.mjs test --package midgard-fault-proofs --file tests/<file>.test.ts
```

The suites read `onchain/plutarch/plutus.json`, which is build output and ignored by
Git. Run one file: a whole fault-proof run takes a long time and a lot of memory.

It does not prove real provider answers, submit delays or chain sync. When the
emulator accepts something the ledger refuses, update the emulator dependency instead
of dropping the test.

## 5. Postgres

Each worker gets its own database, so tests may clear whole tables. The server on
`127.0.0.1:5433` may be shared with other checkouts: leave a running one alone.

- `MIDGARD_SKIP_DB_TESTS=1` skips the database for a file that never uses it.
- `MIDGARD_SKIP_NATIVE_BUILD=1` skips the native build; the files that need it skip.
- `MIDGARD_NODE_TEST_FORKS` limits how many files run at once.

## 6. Devnet and Preprod

Use these only for runtime composition, transport, provider behaviour or recovery.
When one finds a bug, keep the bug out with a test at a lower level.
