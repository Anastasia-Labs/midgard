# Focused tests and builds

```sh
node scripts/contrib.mjs prepare --package mg-sequencer --plan
node scripts/contrib.mjs prepare --package mg-sequencer --execute
node scripts/contrib.mjs test --package mg-sequencer --file tests/validation-worker-pool.test.ts
node scripts/contrib.mjs test --package mg-sequencer --file tests/database.test.ts --seed 42
node scripts/contrib.mjs test --package mg-challenger --maxWorkers 2
node scripts/contrib.mjs test --package mg-sequencer --changed origin/main
node scripts/contrib.mjs test --package midgard-fault-proofs --tier fast
node scripts/contrib.mjs test --package midgard-node-tools --config vitest.watcher-journeys.config.ts \
  --file devnet/watcher-journeys/catalogue.test.ts
node scripts/contrib.mjs build --package midgard-sdk
node scripts/contrib.mjs native --package @al-ft/midgard-mpf-native
node scripts/contrib.mjs boundary --package midgard-core
```

`contrib test` and ordinary package tests read argv, environment, preludes and
prerequisites from `package.json` under `midgardTasks.test`, validated by
`demo/scripts/package-tasks.mjs`. Commands are argv arrays and environment
values are literal strings. Both prepare the declared build, blueprint and
native artifacts through the same owners. Ordinary `pnpm test` then runs the
declared `before` scripts and Vitest with the caller's arguments, inherited
database environment and Vitest exit status. Positional file filters, `-t`,
reporters and CI's shard flags retain their normal Vitest behavior.
[script: scripts/contrib/run-tests.test.mjs]

`contrib test` additionally owns the strict receipt and disposable database
policy below. Its `before` scripts run for whole-package selections without
`--name`. It accepts `--maxWorkers N`, `--exclude GLOB` (repeatable),
`--disableConsoleIntercept` and `--config FILE`; unknown flags fail. `--config`
selects a config in the package directory and requires explicit `--file` paths.
Selected skips remain exit 3.
[script: scripts/contrib/run-tests.test.mjs]

`--file` takes package-relative test paths; without one, the run is the whole
package. Before running, `vitest list` collects the files with the same
configuration and flags. A named file the declared run does not collect (a
fork-sim test, a devnet `node --test` file) is not run: it prints as `SKIPPED`
with what runs it, the `pnpm --dir <package> run test:*` script that names it
or its directory, else a `--config` run for each other `vitest.*.config.*` of
the package, else that nothing does. Package scripts are never run for you.
The rest runs, and the receipt is `partial` (exit 4, not a pass, unlike the
exit 3 of tests skipped by their own conditions); with nothing left to run it
fails. With the caller's own `--exclude` or `--config`, and in a
`contrib gate`, such a file is refused before anything runs, as is a filter
that also selects other files; the receipt then requires the report to cover
exactly the files run. The runner derives the
package's declared build prerequisites, makes its declared blueprint ready
(copied from a checkout with identical inputs and profile, else built with
`deployment:build`), starts the local test Postgres when it does not answer (`scripts/start-test-postgres.sh start`), prepares the native outputs declared by the package, and assigns an invocation-specific disposable database family,
dropped when the run ends. It names the native outputs it prepared in
`MIDGARD_CONTRIB_PREPARED_NATIVE` (a JSON list of paths), so a suite's own
setup skips rebuilding them. File order uses the recorded seed; tests within a
file run in their declared order, as in CI.
A name selector records filtered assertions separately from skipped selected
assertions.

`--changed REF` (exclusive with `--file` and `--tier`) runs the test files
Vitest itself relates to what git reports changed since `REF`
(`vitest list --changed=REF`): commits since the merge base with `REF`, plus
staged, unstaged and untracked files. `--changed HEAD` is the uncommitted work
only. Vitest follows static imports from each test file, so the selection is
asked from source (`MIDGARD_TEST_WORKSPACE_BUNDLE=0`); the per-run workspace
bundles would hide every import into another package. The selected files then
run together with the package's `before` scripts, which a `--file` run skips. A
changed `package.json` or Vitest or Vite configuration selects every test
(Vitest's `forceRerunTriggers`). The summary names the files it selected
(the first 30; the receipt lists all), which answers whether a given test ran. No related file prints `no test file relates
to the changes since REF; nothing to run` and exits 0 with a
`midgard-contrib-changed/v1` result, except in a package with `before`
scripts, which Vitest cannot select among: that package runs whole. The
receipt carries `changed` (the ref and the related files).

The selection follows imports and nothing else. A test that depends on a file
by name only (a fixture read from disk, a spawned script, the compiled
blueprint, a document) is not selected when that file changes. Run the whole
package for such a change; preflight does so for contract sources, and CI
always runs whole suites.
[script: scripts/contrib/run-tests.test.mjs]

`--tier fast|slow` (exclusive with `--file`, `--changed` and `--config`) runs
one tier of a package whose `tests/support/ci-file-durations.json` exists
(midgard-fault-proofs, mg-sequencer, mg-challenger). A file whose CI seconds
in that table reach `SLOW_TIER_FILE_SECONDS` (60, in
`demo/midgard-test-support/vitest.js`) is slow; every other file, including
one the table does not know yet, is fast. The two partition the package, so
fast plus slow is the whole run: run the fast tier while iterating and the
slow tier, or the whole package, before handing over. The tier is the
`MIDGARD_TEST_TIER` environment variable the package config reads
(`withDurationTier`); `pnpm --dir <package> run test:fast` and `test:slow` set
it for an ordinary run. Without `--tier` contrib sets it to `all`, so an
ambient value never narrows a run, and CI never sets it. The tiers move as the
table is refreshed from CI.
[script: scripts/contrib/run-tests.test.mjs]
[script: demo/midgard-test-support/tests/duration-tier.test.mjs]

The terminal gets a short verdict on stderr (counts, then each failed test or
file that failed to load with its first message line, the log and the receipt)
and a compact JSON summary on stdout; `--output FILE` keeps the full receipt,
and the run directory holds the logs and Vitest's JSON report.

Place watcher test checkouts on the project filesystem outside `/tmp`: the
watcher refuses a durable path under `/tmp` (`prepareWatcherJournalDirectory`
and the process-config loader). Keep that guard intact when choosing a
worktree location.

`--source-only` explicitly omits compiled prerequisites. Use it for a suite
whose entire execution stays inside the source resolver; it cannot establish
compiled-worker behavior. A zero-test selection, missing/inconsistent report,
setup error, changed input or changed protected artifact fails. Selected skips
or todos produce exit 3, rather than a complete pass.

## Mutation checks

```sh
node scripts/contrib.mjs mutate --target demo/midgard-core/src/da-request-deadline.ts \
  --from '}, timeoutMs);' --to '}, timeoutMs * 1000);' --expect 'deadline'
node scripts/contrib.mjs mutate restore
```

`contrib mutate` replaces the one occurrence of `--from` with `--to` (taken
verbatim; `--to ''` deletes) in a TypeScript or JavaScript file of a workspace
package, runs `contrib test` with the mutant in place, and puts the file back.
By default the run is the tests in the file's package that Vitest relates to
the uncommitted work, the mutant included (`--changed HEAD`); `--package` and
`--file` name others. It refuses (exit 2) a
replacement that matches no text or more than one, a mutant that does not
parse, and one that changes only comments, types or layout, since TypeScript's
emit is the same and the mutant would look like it survived. Exit 0 means a
test killed it (with `--expect REGEX`, a failure whose file, name or message
matches), 1 that it survived or no test reached it, 3 that the run cannot tell
(no test ran, or the mutant does not build). The original is journaled under
the checkout's git directory before the mutant is written, put back in
`finally` and on SIGINT, SIGTERM and SIGHUP, and verified by hash; a dist the
run rebuilt from the mutant is rebuilt. A process killed outright leaves the
journal, and every later `contrib mutate` refuses until `contrib mutate
restore` puts the file back. Mutate only in a worktree no other session edits:
the mutant is in the tree while the tests run. The receipt is a
`causal-guard-mutant` proof.

## Builds

`contrib boundary --package NAME` builds fresh artifacts, then uses the pinned
pnpm to deploy that package and its production dependencies into a separate
consumer. Ordinary Node resolves its public package specifiers through both
ESM and CommonJS conditions (including nested/array/default exports); installed
CLIs run with `--help`. Source/type-only conditions are reported separately.
An active runtime wildcard is refused until concrete probes are supplied.
Workspace hoisting, source aliases and resolutions outside the consumer cannot
hide missing production dependencies or files excluded by the package manifest.
Every export must finish loading; a zero exit without a complete terminal
export record fails. Receipts bind that record, install/probe logs and a digest of the installed files; the
temporary dependency tree is removed after its unchanged digest is checked.
`demo-boundary` selects affected built packages during ordinary preflight and
all eleven built packages in Node CI. The source-only test-support package
keeps its own tooling suite. Import/help checks do not prove live startup,
database recovery or acceptance behavior.

Package `build` scripts enter the same guard. `midgardTasks.build` owns ordered
argv `steps`, literal `environment`, named `appendEnvironment`, output `dist`
and extra build prerequisites. Runtime workspace dependencies and explicit
build prerequisites form one dependency-ordered closure; each explicit edge
must also name a declared workspace dependency. `prebuild` and `pretest`
lifecycle recipes move into these declarations. Enrollment validates the
generated wrappers. [script: scripts/contrib/enroll-builds.mjs]

`build:contrib-raw` is a generated adapter to the same task executor, copied
into the isolated demo Docker context with `scripts/package-tasks.mjs`.

Native build recipes enter `contrib native`.
Build freshness binds the checkout,
source/dependency/configuration/lock/native/generated-input closure and emitted
file contents; timestamps cannot establish freshness. Doctor and preflight use
the same dist verdict. Inputs conservatively include dependency tests and
fixtures, so some unrelated edits can require an extra rebuild. Gitignored
paths outside source directories (`src/`, `tests/`, `scripts/` and the like),
such as test leftovers and local config, are not inputs; ignored files inside
a source directory still are.

The closure also binds the installed packages
(`demo/node_modules/.pnpm/lock.yaml`), the variables a recipe names, and the
dist bytes of every workspace package a build source imports. A dist can be
fresh only when all of these hold (`scripts/contrib/build-inputs.mjs`):

- Build steps use `tsup` (without `--onSuccess`, `--config`, `--tsconfig`
  or watch flags) or `node [flags] script.mjs|.cjs|.js` (without flags that
  load/evaluate other code or read an env file). Every argv value is literal;
  shell metacharacters never execute. Named appended environment values are
  bound by the stamp. Other programs cannot earn a fresh stamp. The guard
  launches each step directly, so package lifecycle scripts cannot surround
  the task; defining `prebuild:contrib-raw` or `postbuild:contrib-raw` still
  refuses freshness.
- The tsup config (which sets no `onSuccess` or `tsconfig`) and node scripts,
  and every local module they import, are closure files that import only
  `fs`, `fs/promises`, `path`, `url`, `crypto`, `util` and `os` (and `tsup`),
  load no code dynamically (no `eval`, `Function`, global object,
  `constructor`, `_load`, `getBuiltinModule`, bindings, `dlopen`,
  `mainModule`, `createRequire`, or `require`/`import` without a literal
  specifier), name no network global (`fetch`, `WebSocket`, `EventSource`,
  `XMLHttpRequest`), and read `process.env` only by literal name; each name
  is bound. These scans skip comments, and the network scan also skips string
  text. `child_process`, `worker_threads`, `vm`, `net`, `http` and every
  other builtin are refused.
- A tsup public directory (`--publicDir`, or `publicDir` in the config as a
  string literal or `true`) is inside the closure.
- The nearest `tsconfig.json` of the package and of every workspace package its
  sources inline, its `extends` chain, and its `include`, `files`,
  `references`, `baseUrl`, `paths` and `typeRoots` targets are closure files or
  installed packages, and no relative import in the package's or an inlined
  package's `src` leaves the closure.
- `ESBUILD_BINARY_PATH` is unset, and `NODE_OPTIONS` loads no code
  (`--require`, `-r`, `--import`, loaders and the like). `NODE_OPTIONS` is
  split as Node splits it, so a quoted path with a space is one argument.
- After the build, the trace (`scripts/contrib/build-trace.cjs`, preloaded into
  every Node process and worker of the recipe except the corepack executable
  the build `PATH` resolves) accounts for everything the build did. Every
  file opened with read access (`r+`, `a+` and `O_RDWR` included, and
  `openAsBlob`), every copy, rename, link or symlink source (recursively for
  `cp`), every module loaded (ES modules included, recorded by
  `module.registerHooks` as their own kind) and every input esbuild's
  metafile lists is a closure input, an installed package, a dist of the
  package or a compiled dependency, or a file the build created before it
  read it. Only a successful truncating create (`w`, `writeFile` without an
  append flag, a copy or rename destination) counts as created; an append or
  a failed create does not. The default is to refuse: anything the tracer
  cannot classify is recorded as untraced and leaves the dist unstamped. That
  covers any child process but esbuild's installed service binary, a worker
  given its own `execArgv` or an environment that changes the trace or
  `NODE_OPTIONS`, any network connection or use of `fetch`, `WebSocket` or
  `EventSource`, a Node option that loads other code, an esbuild context, an
  fs call on a path it cannot name, and a Node without module hooks. Every
  traced process must report at least one module load, every `tsup` the
  recipe runs must appear as a process that reports an esbuild bundle, and
  every recipe script must appear as a process. Otherwise the build succeeds
  but the dist stays unstamped: the stamp file holds the reasons instead, so
  the next check reports it missing and rebuilds.
- A `node_modules/@types` above the checkout (TypeScript includes every
  ancestor's) leaves every dist unstamped. The reason names it, and the
  doctor and preflight fix advise moving it aside if nothing else needs it,
  then rebuilding. The fix never deletes anything outside the repository.

The guard catches mistakes and ordinary build code, not deliberate evasion.
It does not bind:

- existence probes, `stat`, `readlink` and directory listings, which read no
  file contents;
- package-manager configuration (`.npmrc`) beyond the pinned settings, which
  the exempt launcher reads;
- the files the esbuild binary reads for its own use (it reports what it
  bundled);
- variables tsup or esbuild read internally (`PATH` included).

Installed packages are bound by the install record, not scanned. Code in
them that bypasses Node's fs and module layers (a native addon, an internal
binding, a substituted `process.env`) is outside the trace, as is build code
written to defeat the static scan in ways it does not pattern-match.
Building a fresh dist is a verified no-op: it prints `fresh: skipped` and writes a receipt with
`"status": "fresh"` that points at the receipt of the build that made the dist.
`--force`, or `MIDGARD_CONTRIB_FORCE_BUILD=1` for builds reached through
`pnpm run build`, rebuilds the requested package anyway.

The Go helper disables ambient Git stamping with `-buildvcs=false`: linked
worktrees and source archives must not discover an unrelated ancestor repository.
Its native receipt records source, compiler and binary identities instead.
Watcher TypeScript rebuilds preserve `dist/native`; only the declared Go binary
is excluded from JavaScript output identities. Native receipts still bind its
bytes.

Guarded children use Corepack to select each project's declared package manager,
including bare `pnpm --dir ...` inside nested recipes. The demo pins pnpm 11 and
the docs site pins pnpm 10; an ambient executable cannot select their version.
Corepack must be available. Source folders named `build`, `target` or `dist`
remain inputs; generated outputs are excluded only at their owning project.

Guarded invocations hold an exclusive workspace resource while they write
compiled artifacts (dist, native outputs, the blueprint). `contrib test` holds
it only for that preparation and releases it before the suites start, so test
runs in one checkout proceed side by side. Build steps also enter a host-wide
memory-heavy queue. Nested guarded commands inherit ownership only when their
token and Linux process ancestry match. A build, blueprint copy, raw compiler
or editor that changes a prerequisite under a running suite is caught by the
final digest check, which fails the receipt. It does not freeze external
processes or make mutable dist paths immutable.

Run `node scripts/contrib/enroll-builds.mjs --write` after adding a package
build recipe. CI checks enrollment. Do not invoke a raw recipe as contributor
verification. [script: scripts/contrib/enroll-builds.mjs]
