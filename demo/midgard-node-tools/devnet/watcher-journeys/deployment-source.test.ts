import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";

import { afterAll, describe, expect, it, vi } from "vitest";

import {
  JOURNEY_DEPLOYMENT_ENV,
  selectJourneyDeploymentSource,
} from "./deployment-source.js";
import { loadJourneyContext } from "./live-context.js";
import { openStackJourneyContext } from "./stack-context.js";

// The stack's own loader opens the context unless a test stands in for the
// stack it would attach to.
vi.mock("./stack-context.js", async (importOriginal) => {
  const original = await importOriginal<typeof import("./stack-context.js")>();
  return {
    ...original,
    openStackJourneyContext: vi.fn(original.openStackJourneyContext),
  };
});

const directories: string[] = [];
afterAll(() =>
  Promise.all(
    directories.map((path) => rm(path, { recursive: true, force: true })),
  ),
);
const emptyDirectory = async () => {
  const directory = await mkdtemp(join(tmpdir(), "journey-source-"));
  directories.push(directory);
  return directory;
};

const failureOf = async (action: () => Promise<unknown>) => {
  try {
    await action();
  } catch (cause) {
    return String(cause);
  }
  throw new Error("Expected a failure");
};

const stackEnv = {
  [JOURNEY_DEPLOYMENT_ENV.mode]: "stack",
  [JOURNEY_DEPLOYMENT_ENV.stackConfig]: "/srv/stack/preprod-stack.json",
  [JOURNEY_DEPLOYMENT_ENV.stackRunId]: "drill-1",
  [JOURNEY_DEPLOYMENT_ENV.operator2ComposeProject]: "midgard-node-op2",
  [JOURNEY_DEPLOYMENT_ENV.operator2Endpoint]: "http://127.0.0.1:3100",
};

const devnetStackEnv = {
  [JOURNEY_DEPLOYMENT_ENV.mode]: "devnet-stack",
  [JOURNEY_DEPLOYMENT_ENV.devnetStackRunDirectory]: "/srv/devnets/one",
  [JOURNEY_DEPLOYMENT_ENV.stackRunId]: "drill-1",
};

describe("journey deployment source", () => {
  it("selects nothing without a devnet run directory, so the journey skips", () => {
    expect(selectJourneyDeploymentSource({})).toBeUndefined();
    expect(
      selectJourneyDeploymentSource({
        [JOURNEY_DEPLOYMENT_ENV.mode]: "devnet",
      }),
    ).toBeUndefined();
  });

  it("defaults to the devnet run directory, explicitly or not", async () => {
    const runDirectory = await emptyDirectory();
    for (const env of [
      { [JOURNEY_DEPLOYMENT_ENV.runDirectory]: runDirectory },
      {
        [JOURNEY_DEPLOYMENT_ENV.mode]: "devnet",
        [JOURNEY_DEPLOYMENT_ENV.runDirectory]: runDirectory,
      },
    ]) {
      const source = selectJourneyDeploymentSource(env);
      expect(source).toMatchObject({ mode: "devnet", runDirectory });
    }
  });

  it("opens a devnet run directory exactly as the devnet journey always has", async () => {
    for (const runDirectory of [await emptyDirectory(), "relative/run", ""]) {
      const source = selectJourneyDeploymentSource({
        [JOURNEY_DEPLOYMENT_ENV.runDirectory]: runDirectory,
      });
      expect(source?.mode).toBe("devnet");
      expect(await failureOf(() => source!.open())).toBe(
        await failureOf(() => loadJourneyContext(runDirectory)),
      );
    }
  });

  it("opens a stack by its absolute configuration file and run id, attached to the operator-2 node the environment names", async () => {
    const context = { opened: stackEnv[JOURNEY_DEPLOYMENT_ENV.stackConfig] };
    vi.mocked(openStackJourneyContext).mockResolvedValueOnce(context as never);
    const source = selectJourneyDeploymentSource(stackEnv);
    expect(source).toMatchObject({
      mode: "stack",
      runId: stackEnv[JOURNEY_DEPLOYMENT_ENV.stackRunId],
    });
    expect(await source!.open()).toEqual({
      context,
      attachment: {
        operator2: {
          composeProject: "midgard-node-op2",
          endpoint: "http://127.0.0.1:3100",
        },
      },
    });
    expect(openStackJourneyContext).toHaveBeenLastCalledWith(
      stackEnv[JOURNEY_DEPLOYMENT_ENV.stackConfig],
      stackEnv[JOURNEY_DEPLOYMENT_ENV.stackRunId],
    );
  });

  it("selects a devnet stack by its absolute run directory and run id", () => {
    const source = selectJourneyDeploymentSource(devnetStackEnv);
    expect(source).toMatchObject({ mode: "stack", runId: "drill-1" });
  });

  it("refuses a devnet stack without an absolute run directory or a run id", () => {
    for (const env of [
      {
        ...devnetStackEnv,
        [JOURNEY_DEPLOYMENT_ENV.devnetStackRunDirectory]: "",
      },
      {
        ...devnetStackEnv,
        [JOURNEY_DEPLOYMENT_ENV.devnetStackRunDirectory]: "runs/one",
      },
      { ...devnetStackEnv, [JOURNEY_DEPLOYMENT_ENV.stackRunId]: "" },
    ])
      expect(() => selectJourneyDeploymentSource(env)).toThrow(
        /Devnet-stack mode/u,
      );
  });

  it("refuses to open a run directory that holds no deployed devnet stack", async () => {
    const runDirectory = await emptyDirectory();
    const source = selectJourneyDeploymentSource({
      ...devnetStackEnv,
      [JOURNEY_DEPLOYMENT_ENV.devnetStackRunDirectory]: runDirectory,
    });
    expect(await failureOf(() => source!.open())).toContain(
      "is not a deployed devnet stack run",
    );
  });

  it("refuses a stack without an absolute configuration file, a run id or operator-2's node", () => {
    for (const env of [
      { ...stackEnv, [JOURNEY_DEPLOYMENT_ENV.stackConfig]: "" },
      { ...stackEnv, [JOURNEY_DEPLOYMENT_ENV.stackConfig]: "stack.json" },
      { ...stackEnv, [JOURNEY_DEPLOYMENT_ENV.stackRunId]: "" },
      { ...stackEnv, [JOURNEY_DEPLOYMENT_ENV.operator2ComposeProject]: "" },
      {
        ...stackEnv,
        [JOURNEY_DEPLOYMENT_ENV.operator2ComposeProject]: "Op2 --file x",
      },
      { ...stackEnv, [JOURNEY_DEPLOYMENT_ENV.operator2Endpoint]: "" },
      {
        ...stackEnv,
        [JOURNEY_DEPLOYMENT_ENV.operator2Endpoint]: "127.0.0.1:3100",
      },
      {
        ...stackEnv,
        [JOURNEY_DEPLOYMENT_ENV.operator2Endpoint]:
          "http://127.0.0.1:3100/readyz",
      },
    ])
      expect(() => selectJourneyDeploymentSource(env)).toThrow(/Stack mode/u);
  });

  it("refuses a mixed or unknown mode instead of guessing", () => {
    expect(() =>
      selectJourneyDeploymentSource({
        ...stackEnv,
        [JOURNEY_DEPLOYMENT_ENV.runDirectory]: "/srv/devnet",
      }),
    ).toThrow(JOURNEY_DEPLOYMENT_ENV.runDirectory);
    for (const name of [
      JOURNEY_DEPLOYMENT_ENV.stackConfig,
      JOURNEY_DEPLOYMENT_ENV.stackRunId,
      JOURNEY_DEPLOYMENT_ENV.operator2ComposeProject,
      JOURNEY_DEPLOYMENT_ENV.operator2Endpoint,
    ])
      expect(() =>
        selectJourneyDeploymentSource({
          [JOURNEY_DEPLOYMENT_ENV.runDirectory]: "/srv/devnet",
          [name]: stackEnv[name],
        }),
      ).toThrow(name);
    for (const [env, name] of [
      [
        {
          ...devnetStackEnv,
          [JOURNEY_DEPLOYMENT_ENV.stackConfig]: "/srv/stack/preprod-stack.json",
        },
        JOURNEY_DEPLOYMENT_ENV.stackConfig,
      ],
      [
        {
          ...devnetStackEnv,
          [JOURNEY_DEPLOYMENT_ENV.runDirectory]: "/srv/devnet",
        },
        JOURNEY_DEPLOYMENT_ENV.runDirectory,
      ],
      [
        {
          ...stackEnv,
          [JOURNEY_DEPLOYMENT_ENV.devnetStackRunDirectory]: "/srv/devnets/one",
        },
        JOURNEY_DEPLOYMENT_ENV.devnetStackRunDirectory,
      ],
      [
        {
          ...stackEnv,
          [JOURNEY_DEPLOYMENT_ENV.devnetStackAdversaryNode]: "1",
        },
        JOURNEY_DEPLOYMENT_ENV.devnetStackAdversaryNode,
      ],
    ] as const)
      expect(() => selectJourneyDeploymentSource(env)).toThrow(name);
    expect(() =>
      selectJourneyDeploymentSource({
        [JOURNEY_DEPLOYMENT_ENV.mode]: "preprod",
      }),
    ).toThrow(JOURNEY_DEPLOYMENT_ENV.mode);
  });

  it("opens a stack through the stack's own configuration loader", async () => {
    const missing = join(await emptyDirectory(), "missing-stack.json");
    const source = selectJourneyDeploymentSource({
      ...stackEnv,
      [JOURNEY_DEPLOYMENT_ENV.stackConfig]: missing,
    });
    expect(await failureOf(() => source!.open())).toContain(missing);
  });
});
