import assert from "node:assert/strict";
import {
  appendFileSync,
  cpSync,
  existsSync,
  mkdirSync,
  mkdtempSync,
  readdirSync,
  readFileSync,
  rmSync,
  symlinkSync,
  writeFileSync,
} from "node:fs";
import { tmpdir } from "node:os";
import { dirname, relative, resolve, sep } from "node:path";
import { fileURLToPath } from "node:url";
import test from "node:test";

import { buildPackage, checkBuild } from "./build.mjs";
import { outputIdentity } from "./files.mjs";

// Real tsup builds of midgard-core, midgard-validation over it, and a minimal
// real-tsup tracer-probe package in parallel scratch checkouts: the skip is
// only worth having if a real dist that the verdict calls fresh is the dist a
// rebuild would emit.
const checkout = fileURLToPath(new URL("../..", import.meta.url));
// Repo Tools CI installs midgard-core alone.
const installed = ["midgard-core", "midgard-validation"].every((name) =>
  existsSync(resolve(checkout, "demo", name, "node_modules/tsup")),
);
const required = process.env.MIDGARD_REQUIRE_REAL_BUILDS === "1";

// Workspace links are relative, so verbatim copies resolve inside the scratch
// tree; the shared store is linked entry by entry so its installed lock record
// stays a real scratch file that the input closure can read.
const mirrorInstall = (scratch) => {
  const store = resolve(checkout, "demo/node_modules");
  const copy = resolve(scratch, "demo/node_modules");
  mkdirSync(resolve(copy, ".pnpm"), { recursive: true });
  for (const entry of readdirSync(store))
    if (![".pnpm", ".modules.yaml"].includes(entry))
      symlinkSync(resolve(store, entry), resolve(copy, entry));
  for (const entry of readdirSync(resolve(store, ".pnpm")))
    if (entry === "lock.yaml")
      cpSync(resolve(store, ".pnpm", entry), resolve(copy, ".pnpm", entry));
    else
      symlinkSync(
        resolve(store, ".pnpm", entry),
        resolve(copy, ".pnpm", entry),
      );
};

const scratchCheckout = (
  t,
  packages = ["l1-node-transport", "midgard-core", "midgard-validation"],
) => {
  const scratch = mkdtempSync(resolve(tmpdir(), "midgard-build-fresh-"));
  t.after(() => rmSync(scratch, { recursive: true, force: true }));
  for (const path of [
    "demo/package.json",
    "demo/pnpm-lock.yaml",
    "demo/pnpm-workspace.yaml",
    // midgard-validation's build writes its vendored imports with it.
    "demo/scripts/lib/vendored-imports.mjs",
  ]) {
    mkdirSync(resolve(scratch, path, ".."), { recursive: true });
    cpSync(resolve(checkout, path), resolve(scratch, path));
  }
  // midgard-core inlines l1-node-transport's sources through the
  // `midgard-source` condition, so its build needs that package too.
  for (const name of packages) {
    const packageRoot = resolve(checkout, "demo", name);
    cpSync(packageRoot, resolve(scratch, "demo", name), {
      recursive: true,
      verbatimSymlinks: true,
      filter: (source) => {
        const rel = relative(packageRoot, source);
        if (!rel) return true;
        const segments = rel.split(sep);
        return (
          !["dist", "vendor"].includes(segments[0]) &&
          !(
            segments.at(-1) === "target" &&
            existsSync(resolve(dirname(source), "Cargo.toml"))
          )
        );
      },
    });
  }
  mirrorInstall(scratch);
  return scratch;
};

const makeHelpers = (root) => {
  const build = (name, { env = {}, force = false } = {}) =>
    buildPackage(root, name, { env: { ...process.env, ...env }, force });
  const rebuilt = (receipt) => {
    assert.equal(receipt.status, "passed", receipt.reason ?? receipt.path);
    assert.equal(
      receipt.steps.length,
      JSON.parse(
        readFileSync(
          resolve(
            root,
            "demo",
            receipt.package === "@al-ft/midgard-core"
              ? "midgard-core"
              : receipt.package.replace("@al-ft/", ""),
            "package.json",
          ),
          "utf8",
        ),
      ).midgardTasks.build.steps.length,
    );
    assert.equal(receipt.fresh, undefined);
  };
  const skipped = (receipt) => {
    assert.equal(receipt.status, "fresh");
    assert.equal(receipt.fresh, "skipped");
    assert.equal(receipt.steps.length, 0);
    assert.equal(receipt.exitCode, 0);
  };
  return { build, rebuilt, skipped };
};

// Minimal single-entry package running the exact installed `tsup` binary
// (`--format esm,cjs --dts --clean`) so tracer/unstamped guard coverage tests
// the real bundler & module hooks without recompiling 70+ entry points 8 times.
const addTracerProbePackage = (root) => {
  const dir = resolve(root, "demo/tracer-probe");
  mkdirSync(resolve(dir, "src"), { recursive: true });
  cpSync(
    resolve(checkout, "demo/midgard-core/node_modules"),
    resolve(dir, "node_modules"),
    { recursive: true, verbatimSymlinks: true },
  );
  writeFileSync(
    resolve(dir, "tsconfig.json"),
    `${JSON.stringify(
      {
        compilerOptions: {
          target: "ES2022",
          module: "ESNext",
          moduleResolution: "Bundler",
          strict: true,
          declaration: true,
          skipLibCheck: true,
        },
        include: ["src"],
      },
      null,
      2,
    )}\n`,
  );
  writeFileSync(resolve(dir, "src/index.ts"), "export const probeValue = 1;\n");
  writeFileSync(
    resolve(dir, "tsup.config.ts"),
    'import { defineConfig } from "tsup";\n\nexport default defineConfig({\n  removeNodeProtocol: false,\n});\n',
  );
  writeFileSync(
    resolve(dir, "package.json"),
    `${JSON.stringify(
      {
        name: "@al-ft/tracer-probe",
        type: "module",
        scripts: {
          build:
            "node ../../scripts/contrib.mjs build --package @al-ft/tracer-probe",
        },
        midgardTasks: {
          build: {
            steps: [
              {
                command: [
                  "tsup",
                  "src/index.ts",
                  "--format",
                  "esm,cjs",
                  "--dts",
                  "--clean",
                ],
              },
            ],
            outputs: ["dist"],
          },
        },
      },
      null,
      2,
    )}\n`,
  );
  return "@al-ft/tracer-probe";
};

test(
  "a guarded build is a verified no-op exactly while its dist is provably fresh",
  {
    concurrency: true,
    skip:
      !installed && !required
        ? "demo dependencies are not installed (pnpm --dir demo install); set MIDGARD_REQUIRE_REAL_BUILDS=1 to make this a failure"
        : false,
  },
  async (t) => {
    assert.ok(
      installed,
      "MIDGARD_REQUIRE_REAL_BUILDS=1 needs an installed demo workspace",
    );

    const coreLane = t.test(
      "real midgard-core fresh skip, ambient env, force, source edit, and tampered dist",
      async (st) => {
        const root = scratchCheckout(st, ["l1-node-transport", "midgard-core"]);
        const core = "@al-ft/midgard-core";
        const coreDist = "demo/midgard-core/dist";
        const { build, rebuilt, skipped } = makeHelpers(root);

        rebuilt(await build(core));
        const emitted = outputIdentity(root, coreDist).sha256;

        await st.test("a fresh dist skips without touching it", async () => {
          const stamp = readFileSync(
            resolve(root, coreDist, ".contrib-build-v1.json"),
          );
          skipped(await build(core));
          assert.deepEqual(
            readFileSync(resolve(root, coreDist, ".contrib-build-v1.json")),
            stamp,
          );
          assert.equal(outputIdentity(root, coreDist).sha256, emitted);
        });

        await st.test(
          "environment the recipe never names leaves the emitted bytes unchanged",
          async () => {
            const ambient = {
              MIDGARD_DEPLOYMENT_PROFILE: "preprod-testing",
              NODE_ENV: "production",
            };
            skipped(await build(core, { env: ambient }));
            rebuilt(await build(core, { env: ambient, force: true }));
            assert.equal(outputIdentity(root, coreDist).sha256, emitted);
            skipped(await build(core));
          },
        );

        // `--force` is exercised above; `pnpm run build` reaches the guard with
        // only the environment to carry the request.
        await st.test(
          "MIDGARD_CONTRIB_FORCE_BUILD rebuilds a fresh dist",
          async () => {
            rebuilt(
              await build(core, { env: { MIDGARD_CONTRIB_FORCE_BUILD: "1" } }),
            );
            assert.equal(outputIdentity(root, coreDist).sha256, emitted);
          },
        );

        await st.test("a source edit rebuilds", async () => {
          const source = resolve(root, "demo/midgard-core/src/hex.ts");
          appendFileSync(source, "\nexport const freshnessProbe = 1;\n");
          assert.match(checkBuild(root, core).reason, /build inputs changed/u);
          rebuilt(await build(core));
          assert.match(
            readFileSync(resolve(root, coreDist, "hex.js"), "utf8"),
            /freshnessProbe/u,
          );
          skipped(await build(core));
        });

        await st.test(
          "a tampered or missing dist output rebuilds",
          async () => {
            const before = outputIdentity(root, coreDist).sha256;
            const index = resolve(root, coreDist, "index.js");
            const original = readFileSync(index);
            appendFileSync(index, "\n// tampered\n");
            assert.match(checkBuild(root, core).reason, /contents changed/u);
            writeFileSync(index, original);
            assert.equal(checkBuild(root, core).status, "fresh");
            rmSync(resolve(root, coreDist, "hex.cjs"));
            assert.match(checkBuild(root, core).reason, /contents changed/u);
            rebuilt(await build(core));
            assert.ok(existsSync(resolve(root, coreDist, "hex.cjs")));
            assert.equal(outputIdentity(root, coreDist).sha256, before);
          },
        );
      },
    );

    const consumerLane = t.test(
      "a consumer is rebuilt for a dependency source its build read, not for its dist",
      async (st) => {
        const root = scratchCheckout(st);
        const core = "@al-ft/midgard-core";
        const coreDist = "demo/midgard-core/dist";
        const validation = "@al-ft/midgard-validation";
        const { build, rebuilt, skipped } = makeHelpers(root);

        rebuilt(await build(validation));
        skipped(await build(validation));
        appendFileSync(
          resolve(root, coreDist, "index.js"),
          "\n// substituted\n",
        );
        assert.match(
          checkBuild(root, validation).reason,
          /dependency @al-ft\/midgard-core is stale/u,
        );
        // Rebuilding the dependency is all it takes.
        skipped(await build(validation));
        assert.equal(checkBuild(root, core).status, "fresh");
        const emittedTypes = outputIdentity(
          root,
          "demo/midgard-validation/dist",
        ).sha256;
        appendFileSync(
          resolve(root, "demo/midgard-core/src/hex.ts"),
          "\nexport const secondProbe = 2;\n",
        );
        const read = JSON.parse(
          readFileSync(
            resolve(
              root,
              "demo/midgard-validation/dist/.contrib-build-v1.json",
            ),
          ),
        ).traced.reads.includes("demo/midgard-core/src/hex.ts");
        // Whichever way the guard decides, a forced build agrees with it.
        const receipt = await build(validation);
        if (read) rebuilt(receipt);
        else {
          skipped(receipt);
          rebuilt(await build(validation, { force: true }));
          assert.equal(
            outputIdentity(root, "demo/midgard-validation/dist").sha256,
            emittedTypes,
          );
        }
      },
    );

    const vendorLane = t.test(
      "a missing output the build declares besides dist rebuilds",
      async (st) => {
        const root = scratchCheckout(st);
        const validation = "@al-ft/midgard-validation";
        const vendor = resolve(root, "demo/midgard-validation/vendor");
        const { build, rebuilt, skipped } = makeHelpers(root);

        rebuilt(await build(validation));
        skipped(await build(validation));
        rmSync(vendor, { recursive: true });
        assert.match(checkBuild(root, validation).reason, /contents changed/u);
        rebuilt(await build(validation));
        assert.ok(existsSync(resolve(vendor, "merkle-patricia-forestry")));
        skipped(await build(validation));
      },
    );

    const tracerLane = t.test(
      "real tsup tracer tracks outside reads and refuses unstamped side effects",
      async (st) => {
        const root = scratchCheckout(st, []);
        const probe = addTracerProbePackage(root);
        const { build, rebuilt, skipped } = makeHelpers(root);

        const configPath = resolve(root, "demo/tracer-probe/tsup.config.ts");
        const originalConfig = readFileSync(configPath, "utf8");
        const packagePath = resolve(root, "demo/tracer-probe/package.json");
        const originalPackage = readFileSync(packagePath, "utf8");
        const withConfig = (imports, statement, option = "") =>
          writeFileSync(
            configPath,
            `${imports}\n${originalConfig.replace(
              "export default defineConfig({",
              `${statement}\n\nexport default defineConfig({${option}`,
            )}`,
          );
        const withArguments = (...args) => {
          const pkg = JSON.parse(originalPackage);
          pkg.midgardTasks.build.steps[0].command.push(...args);
          writeFileSync(packagePath, JSON.stringify(pkg, null, 2));
        };
        const restore = () => {
          writeFileSync(configPath, originalConfig);
          writeFileSync(packagePath, originalPackage);
        };

        // Three routes by which a build reads a repository file nobody declared.
        await st.test(
          "a file outside the package that the build read is an input",
          async () => {
            for (const [file, use] of [
              [
                "outside/banner.txt",
                () =>
                  withConfig(
                    'import { readFileSync } from "node:fs";',
                    "",
                    'banner: { js: readFileSync(new URL("../../outside/banner.txt", import.meta.url), "utf8") },',
                  ),
              ],
              [
                "outside/injected.js",
                () => withArguments("--inject", "../../outside/injected.js"),
              ],
              [
                "outside/copied/asset.txt",
                () =>
                  withConfig(
                    'import { cpSync } from "node:fs";',
                    'cpSync(new URL("../../outside/copied", import.meta.url), new URL("../../made", import.meta.url), { recursive: true });',
                  ),
              ],
            ]) {
              mkdirSync(resolve(root, file, ".."), { recursive: true });
              writeFileSync(resolve(root, file), "/* outside */");
              use();
              rebuilt(await build(probe));
              assert.equal(checkBuild(root, probe).status, "fresh", file);
              writeFileSync(resolve(root, file), "/* edited */");
              assert.ok(
                checkBuild(root, probe).reason.includes(
                  `build inputs changed (${file})`,
                ),
                checkBuild(root, probe).reason,
              );
              restore();
            }
          },
        );

        await st.test(
          "a build that did what no stamp can bind stays unstamped",
          async () => {
            for (const [use, reason] of [
              [
                () =>
                  withConfig(
                    "",
                    'fetch("http://127.0.0.1:1/").catch(() => undefined);',
                  ),
                /build ran network fetch, which the trace cannot follow/u,
              ],
              [
                () =>
                  withConfig(
                    'import { execFileSync } from "node:child_process";',
                    'execFileSync("cat", [new URL("../../outside/banner.txt", import.meta.url).pathname]);',
                  ),
                /build ran child process execFileSync cat \S*banner\.txt, which the trace cannot follow/u,
              ],
              [
                () => withArguments("--publicDir", "../../outside"),
                /build copies a public directory/u,
              ],
              [
                () =>
                  withConfig(
                    'import { readFileSync } from "node:fs";',
                    `readFileSync(${JSON.stringify(process.execPath)});`,
                  ),
                /which is outside the checkout and its installed packages/u,
              ],
            ]) {
              use();
              const receipt = await build(probe);
              assert.equal(receipt.status, "passed", receipt.reason);
              assert.match(receipt.reason, reason);
              const verdict = checkBuild(root, probe);
              assert.equal(verdict.status, "missing");
              assert.match(verdict.reason, reason);
              restore();
            }
            rebuilt(await build(probe));
            skipped(await build(probe));
          },
        );
      },
    );

    await Promise.all([coreLane, consumerLane, vendorLane, tracerLane]);
  },
);
