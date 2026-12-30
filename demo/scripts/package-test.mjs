import { spawnSync } from "node:child_process";
import { readFileSync, realpathSync } from "node:fs";
import { connect } from "node:net";
import { resolve } from "node:path";
import { pinnedPnpm } from "../../scripts/contrib/pnpm.mjs";
import { withResource } from "../../scripts/contrib/resources.mjs";
import {
  prepareArtifacts,
  prepareNativeArtifacts,
} from "../../scripts/contrib/tests.mjs";
import {
  packageTestTask,
  runTaskProcess,
  taskEnvironment,
  taskProcess,
} from "./package-tasks.mjs";

const cwd = process.cwd();
const root = realpathSync(resolve(cwd, "../.."));
const pkg = JSON.parse(readFileSync(resolve(cwd, "package.json"), "utf8"));
const task = packageTestTask(pkg);
if (!task) throw new Error(`${pkg.name}: no midgardTasks.test declaration`);

const tcpListening = (host, port, timeoutMs = 500) =>
  new Promise((done) => {
    const socket = connect({ host, port });
    const finish = (open) => {
      socket.destroy();
      done(open);
    };
    socket.setTimeout(timeoutMs, () => finish(false));
    socket.once("connect", () => finish(true));
    socket.once("error", () => finish(false));
  });

const needsPostgres = (task.prerequisites ?? []).some(
  (prerequisite) => prerequisite.kind === "postgres",
);
const extraEnv = {};
if (
  needsPostgres &&
  process.env.CI !== "true" &&
  process.env.MIDGARD_SKIP_DB_TESTS !== "1" &&
  process.env.MIDGARD_NO_AUTO_POSTGRES !== "1"
) {
  const host = process.env.POSTGRES_HOST ?? "127.0.0.1";
  const port = process.env.POSTGRES_PORT ?? "5433";
  const user = process.env.POSTGRES_USER ?? "postgres";
  const password = process.env.POSTGRES_PASSWORD ?? "postgres";
  const db = process.env.POSTGRES_DB ?? "postgres";
  if (
    (host === "127.0.0.1" || host === "localhost") &&
    (process.env.POSTGRES_PORT === undefined || port === "5433") &&
    !(await tcpListening(host, Number(port)))
  ) {
    const start = spawnSync(
      "bash",
      [resolve(root, "scripts/start-test-postgres.sh"), "start"],
      {
        cwd: root,
        env: {
          ...process.env,
          PGHOST: host,
          PGPORT: port,
          PGUSER: user,
          PGPASSWORD: password,
        },
        stdio: "inherit",
      },
    );
    if (start.error) throw start.error;
    if (start.status !== 0) process.exit(start.status ?? 1);
  }
  if (process.env.POSTGRES_HOST === undefined) extraEnv.POSTGRES_HOST = host;
  if (process.env.POSTGRES_PORT === undefined) extraEnv.POSTGRES_PORT = port;
  if (process.env.POSTGRES_USER === undefined) extraEnv.POSTGRES_USER = user;
  if (process.env.POSTGRES_PASSWORD === undefined)
    extraEnv.POSTGRES_PASSWORD = password;
  if (process.env.POSTGRES_DB === undefined) extraEnv.POSTGRES_DB = db;
  if (process.env.NETWORK === undefined) extraEnv.NETWORK = "Preprod";
}

const native = await withResource(`workspace:${root}`, async (ownedEnv) => {
  await prepareArtifacts(root, [pkg.name], { env: ownedEnv });
  return prepareNativeArtifacts(root, pkg.name, { env: ownedEnv });
});
if (native.length > 0) {
  extraEnv.MIDGARD_CONTRIB_PREPARED_NATIVE = JSON.stringify(
    native.flatMap(({ outputs }) =>
      Object.keys(outputs.files).map((file) => resolve(root, file)),
    ),
  );
}
// Ordinary package scripts preserve Vitest's argv, environment and exit status.
// Contrib separately owns selected-file evidence and disposable database policy.
for (const step of task.before ?? []) {
  const code = await runTaskProcess({
    ...pinnedPnpm(cwd, step.command.slice(1)),
    env: { ...taskEnvironment(step), ...extraEnv },
  });
  if (code !== 0) process.exit(code);
}
const forwardedArgs = process.argv.slice(2);
if (forwardedArgs[0] === "--") forwardedArgs.shift();
const proc = taskProcess(
  { ...task, command: [...task.command, ...forwardedArgs] },
  cwd,
);
process.exitCode = await runTaskProcess({
  ...proc,
  env: { ...proc.env, ...extraEnv },
});
