import { relative } from "node:path";
import { stripVTControlCharacters } from "node:util";

const VALUE_FLAGS = new Set(["config", "exclude", "maxWorkers"]);
const BOOLEAN_FLAGS = new Set(["disableConsoleIntercept"]);

export const declaredTestCommand = (task) => {
  const command = {
    env: task.environment ?? {},
    config: undefined,
    exclude: [],
    maxWorkers: undefined,
    disableConsoleIntercept: false,
    preludes: task.before ?? [],
  };
  const flags = task.command.slice(2);
  for (let index = 0; index < flags.length; index += 1) {
    const [, name, inline] = /^--([^=]+)(?:=(.*))?$/u.exec(flags[index]) ?? [];
    if (BOOLEAN_FLAGS.has(name) && inline === undefined) command[name] = true;
    else if (VALUE_FLAGS.has(name)) {
      const value = inline ?? flags[++index];
      if (value === undefined || value.startsWith("--"))
        throw new Error(`--${name} needs a value`);
      if (name === "exclude") command.exclude.push(value);
      else command[name] = value;
    } else
      throw new Error(
        `contrib test does not understand '${flags[index]}' in midgardTasks.test.command`,
      );
  }
  return command;
};

/** The script's command with the caller's flags added. */
export const withCallerFlags = (command, flags = {}) => ({
  ...command,
  config: flags.config ?? command.config,
  exclude: [...command.exclude, ...(flags.exclude ?? [])],
  maxWorkers: flags.maxWorkers ?? command.maxWorkers,
  disableConsoleIntercept:
    command.disableConsoleIntercept || Boolean(flags.disableConsoleIntercept),
});

/** Vitest argv flags for a command, in the `--flag=value` form. */
export const vitestFlags = (command) => [
  ...(command.config === undefined ? [] : [`--config=${command.config}`]),
  ...command.exclude.map((glob) => `--exclude=${glob}`),
  ...(command.maxWorkers === undefined
    ? []
    : [`--maxWorkers=${command.maxWorkers}`]),
  ...(command.disableConsoleIntercept ? ["--disableConsoleIntercept"] : []),
];

// An error as Vitest reports it: its message, then stack frames. The message
// is kept short enough for ten failures to stay readable, and the location is
// the first frame outside installed packages.
const MESSAGE_LINES = 12;
const FRAME = /^\s*at .*?\(?(?:file:\/\/)?(\/[^():]+):(\d+):\d+\)?$/u;
const errorOf = (text, directory) => {
  const lines = stripVTControlCharacters(String(text ?? "")).split("\n");
  const frame = lines.findIndex((line) => /^\s*at /u.test(line));
  const message = lines
    .slice(0, frame === -1 ? undefined : frame)
    .map((line) => line.trimEnd())
    .filter(Boolean);
  const [, path, line] =
    lines
      .map((line) => FRAME.exec(line))
      .find((match) => match && !match[1].includes("/node_modules/")) ?? [];
  return {
    message: [
      ...message.slice(0, MESSAGE_LINES),
      ...(message.length > MESSAGE_LINES ? ["..."] : []),
    ].join("\n"),
    ...(path ? { at: `${relative(directory, path)}:${line}` } : {}),
  };
};

/**
 * What failed in a Vitest JSON report, one entry per failed test or per file
 * that failed outside any test (an import or setup error).
 */
export const failures = (report, directory) =>
  (report.testResults ?? []).flatMap((suite) => {
    const file = relative(directory, suite.name);
    const failed = (suite.assertionResults ?? []).filter(
      (assertion) => assertion.status === "failed",
    );
    if (failed.length)
      return failed.map((assertion) => ({
        file,
        test:
          assertion.fullName ??
          [...(assertion.ancestorTitles ?? []), assertion.title].join(" > "),
        ...errorOf(assertion.failureMessages?.[0], directory),
      }));
    return suite.status === "failed"
      ? [{ file, ...errorOf(suite.message, directory) }]
      : [];
  });

/** A named file the run did not collect, and what runs it. */
export const skippedLines = ({ file, reason, commands }) => [
  `  SKIPPED ${file}: ${reason}`,
  ...commands.map((command) => `       run: ${command}`),
];

// A --changed run names what it selected, so a reader can see whether the
// test they care about ran. A change that reaches most of a suite is cut off.
const RELATED_FILES_SHOWN = 30;

/** A few lines a person can read: the verdict, what failed, where to look. */
export const summaryLines = (receipt, { limit = 10 } = {}) => {
  const counts = receipt.counts;
  const lines = [
    `contrib test ${receipt.package}: ${receipt.status}` +
      (counts
        ? ` (${counts.passed} passed, ${counts.failed} failed, ${counts.skipped} skipped, in ${receipt.selectedFiles?.length ?? 0} file(s), seed ${receipt.seed})`
        : ""),
  ];
  if (receipt.changed) {
    const related = receipt.changed.files;
    lines.push(
      `  changed since ${receipt.changed.since}: ${related.length ? `${related.length} related file(s)` : "no related file, whole suite run"}`,
      ...related.slice(0, RELATED_FILES_SHOWN).map((file) => `    ${file}`),
    );
    if (related.length > RELATED_FILES_SHOWN)
      lines.push(
        `    ... ${related.length - RELATED_FILES_SHOWN} more, all listed in the receipt`,
      );
  }
  if (receipt.reason) lines.push(`  ${receipt.reason}`);
  if (receipt.reportError) lines.push(`  report: ${receipt.reportError}`);
  for (const failure of (receipt.failures ?? []).slice(0, limit))
    lines.push(
      `  FAIL ${failure.file}${failure.test ? ` > ${failure.test}` : ""}`,
      ...(failure.message
        ? failure.message.split("\n").map((line) => `       ${line}`)
        : []),
      ...(failure.at ? [`       at ${failure.at}`] : []),
    );
  if ((receipt.failures?.length ?? 0) > limit)
    lines.push(`  ... ${receipt.failures.length - limit} more`);
  lines.push(...(receipt.skipped ?? []).flatMap(skippedLines));
  for (const step of receipt.steps ?? [])
    if (step.exitCode !== 0 || step.reason)
      lines.push(`  log: ${step.logPath}`);
  if (receipt.logTail) lines.push(receipt.logTail);
  lines.push(`  receipt: ${receipt.path}`);
  return lines;
};
