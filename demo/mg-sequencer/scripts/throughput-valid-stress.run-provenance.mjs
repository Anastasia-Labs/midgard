import { execFile } from "node:child_process";
import { createHash } from "node:crypto";
import fs from "node:fs";
import path from "node:path";
import { promisify } from "node:util";

import { updateFramedHash } from "./throughput-valid-stress.create-runtime-sampler.mjs";
import {
  benchmarkMode,
  benchmarkScriptPath,
  pgStatStatementsEnabled,
  pkgRoot,
  pyroscopeEnabled,
} from "./throughput-valid-stress.settings.mjs";

const execFileAsync = promisify(execFile);

export const maybeStartPyroscope = async () => {
  if (!pyroscopeEnabled) {
    return { enabled: false };
  }
  try {
    const pyroscope = await import("@pyroscope/nodejs");
    const client = pyroscope.default ?? pyroscope;
    client.init({
      serverAddress:
        process.env.PYROSCOPE_SERVER_ADDRESS ?? "http://pyroscope:4040",
      appName:
        process.env.PYROSCOPE_APPLICATION_NAME ?? "midgard-node-benchmark",
      tags: {
        benchmark: "l2-throughput",
        mode: benchmarkMode,
      },
    });
    client.start();
    return { enabled: true, mode: "pyroscope" };
  } catch (error) {
    return {
      enabled: false,
      error: `Pyroscope requested but @pyroscope/nodejs could not be started: ${error instanceof Error ? error.message : String(error)}`,
    };
  }
};

export const readPgStatStatements = async (env, label) => {
  if (!pgStatStatementsEnabled) {
    return { enabled: false };
  }
  const host = process.env.POSTGRES_HOST ?? env.POSTGRES_HOST ?? "localhost";
  const port = process.env.POSTGRES_PORT ?? env.POSTGRES_PORT ?? "5432";
  const user = process.env.POSTGRES_USER ?? env.POSTGRES_USER ?? "postgres";
  const database = process.env.POSTGRES_DB ?? env.POSTGRES_DB ?? "midgard";
  const password =
    process.env.POSTGRES_PASSWORD ?? env.POSTGRES_PASSWORD ?? "postgres";
  const query = `
    select queryid,calls,total_exec_time,mean_exec_time,rows,
           left(regexp_replace(query, '\\s+', ' ', 'g'), 240) as query
    from pg_stat_statements
    order by total_exec_time desc
    limit 20
  `;
  try {
    const { stdout } = await execFileAsync(
      "psql",
      [
        "-h",
        host,
        "-p",
        String(port),
        "-U",
        user,
        "-d",
        database,
        "-At",
        "-F",
        "\t",
        "-c",
        query,
      ],
      {
        env: {
          ...process.env,
          PGPASSWORD: password,
        },
        timeout: 10_000,
      },
    );
    return {
      enabled: true,
      label,
      rows: stdout
        .trim()
        .split("\n")
        .filter((line) => line.length > 0)
        .map((line) => {
          const [queryid, calls, totalExecTime, meanExecTime, rows, queryText] =
            line.split("\t");
          return {
            queryid,
            calls: Number(calls),
            totalExecTimeMs: Number(totalExecTime),
            meanExecTimeMs: Number(meanExecTime),
            rows: Number(rows),
            query: queryText,
          };
        }),
    };
  } catch (error) {
    return {
      enabled: true,
      label,
      error: error instanceof Error ? error.message : String(error),
    };
  }
};

const regularFilesUnder = (relativeDirectory) => {
  const root = path.resolve(pkgRoot, relativeDirectory);
  if (!fs.existsSync(root)) return [];
  const files = [];
  const visit = (absoluteDirectory) => {
    for (const entry of fs.readdirSync(absoluteDirectory, {
      withFileTypes: true,
    })) {
      const absolute = path.join(absoluteDirectory, entry.name);
      if (entry.isDirectory()) visit(absolute);
      else if (entry.isFile()) {
        files.push(path.relative(pkgRoot, absolute).replaceAll(path.sep, "/"));
      }
    }
  };
  visit(root);
  return files;
};

const readSourceTreeIdentity = () => {
  const sourceFiles = [
    "../pnpm-lock.yaml",
    "../lucid-midgard/package.json",
    "../midgard-core/package.json",
    "../midgard-sdk/package.json",
    "../midgard-validation/package.json",
    ".env.example",
    ".env.benchmark",
    "Dockerfile",
    "docker-compose.benchmark.yaml",
    "docker-compose.kupmios.yaml",
    "docker-compose.yaml",
    "package.json",
    "../midgard-mpf-native/native/Cargo.lock",
    "../midgard-mpf-native/native/Cargo.toml",
    "tsconfig.json",
    "tsup.config.ts",
    "scripts/stress.benchmark.env",
    ...regularFilesUnder("src"),
    ...regularFilesUnder("scripts"),
    ...regularFilesUnder("../midgard-mpf-native/native/src"),
    ...regularFilesUnder("../patches"),
    ...regularFilesUnder("../lucid-midgard/src"),
    ...regularFilesUnder("../midgard-core/src"),
    ...regularFilesUnder("../midgard-sdk/src"),
    ...regularFilesUnder("../midgard-validation/src"),
  ]
    .filter((relativePath) =>
      fs.existsSync(path.resolve(pkgRoot, relativePath)),
    )
    .sort();
  const hash = createHash("sha256");
  for (const relativePath of sourceFiles) {
    updateFramedHash(
      hash,
      relativePath,
      fs.readFileSync(path.resolve(pkgRoot, relativePath)),
    );
  }
  return {
    sourceTreeSha256: hash.digest("hex"),
    sourceTreeFileCount: sourceFiles.length,
  };
};

export const readGitMetadata = async () => {
  try {
    const [
      { stdout: commitStdout },
      { stdout: statusStdout },
      { stdout: diffStdout },
    ] = await Promise.all([
      execFileAsync("git", ["rev-parse", "HEAD"], { cwd: pkgRoot }),
      execFileAsync("git", ["status", "--short"], { cwd: pkgRoot }),
      execFileAsync(
        "git",
        ["diff", "--binary", "--no-ext-diff", "HEAD", "--"],
        { cwd: pkgRoot, maxBuffer: 64 * 1024 * 1024 },
      ),
    ]);
    const statusShort = statusStdout.trim().split("\n").filter(Boolean);
    return {
      commit: commitStdout.trim(),
      dirty: statusStdout.trim().length > 0,
      statusShort,
      statusSha256: createHash("sha256")
        .update(`${statusShort.join("\n")}\n`)
        .digest("hex"),
      trackedDiffSha256: createHash("sha256").update(diffStdout).digest("hex"),
      benchmarkScriptSha256: createHash("sha256")
        .update(fs.readFileSync(benchmarkScriptPath))
        .digest("hex"),
      ...readSourceTreeIdentity(),
    };
  } catch (error) {
    return {
      commit: null,
      dirty: null,
      error: error instanceof Error ? error.message : String(error),
    };
  }
};
