# TypeScript details

## What moves besides the imports

- **Package exports.** When the file is a subpath in the package's `exports`, change
  every condition of that entry.
- **Build entries.** Some packages list their `tsup` entry files in the `build` script.
- **Paths computed from the file's own location**, such as
  `new URL("..", import.meta.url)`. The depth changes. The verifier reports this, and it
  is a correct edit.
- **CI path filters, scripts and documents** that name the file.
- **Order of evaluation.** A top-level side effect, such as adding to a registry, now runs
  when its new module loads.

## Moving code to another package

- Import another package by name, never through `../<package>/src`. Add the workspace
  dependency and the `exports` entry when they are missing.
- `demo/mg-challenger` imports nothing from `mg-sequencer`, `midgard-node-tools` or
  `da-committee-node`, because the challenger checks the operator independently. Code
  that both need goes in a shared package.

ESLint enforces both.

## The verifier

- `--before <ref>:<path>` can be repeated and is read from Git. Use `HEAD` while the split
  is not committed, and `<split-commit>^` afterwards.
- `--after <path>` can be repeated. A directory means every TypeScript file in it. Name
  exactly the files of the split, and the old file if it still exists.
- It ignores comments, formatting, imports and re-exports. It does not check the public
  exports or the order in which modules run.
