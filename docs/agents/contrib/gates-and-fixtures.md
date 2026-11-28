# Reusable behavior gates and fixtures

```sh
node scripts/contrib.mjs gate list
node scripts/contrib.mjs gate deployment-fit --plan
node scripts/contrib.mjs gate recovery-scenarios --seed 42
node scripts/contrib.mjs gate process-boundaries
node scripts/contrib.mjs gate lifecycle
node scripts/contrib.mjs gate runtime-progress
node scripts/contrib.mjs gate policy-matrix
node scripts/contrib.mjs gate input-envelopes
node scripts/contrib.mjs gate database-isolation --seed 17
```

Each gate runs the suites `GATES` in `scripts/contrib/gates.mjs` names for
it. The registry is executable: every literal file exists and every wildcard
collects a nonempty set. These are synthetic/emulator engineering gates; each
suite's assertions determine its coverage.

Shared test support exports `database-identity`; read it before writing a
cleanup identity.

Node database cleanup uses the schema's table inventory, restores the schema's
seed rows, attests the exact disposable shard and refuses uncatalogued public
tables. Test names are validated before identifier interpolation.
Reset only this invocation's disposable database. [runtime: resetApplicationTables]

For large witnesses, use `measure --file FILE --file FILE --maximum-bytes N`.
It hashes streams, compares exact serialized identity, reports total/unique
retained bytes and refuses a file over the stated bound. SHA-256 equality is
local dedup identity; protocol authentication, trace coordinates, execution
units and L1 carriage are established by the owning envelope/publication gates.
