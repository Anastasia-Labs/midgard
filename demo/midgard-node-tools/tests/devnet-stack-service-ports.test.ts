import { expect, it } from "vitest";

import {
  furtherNodePorts,
  type RunEnv,
  servicePorts,
} from "../src/devnet-stack/layout.js";

const run: RunEnv = {
  runId: "synthetic",
  composeProject: "synthetic",
  networkMagic: 42,
  ogmiosPort: 2337,
  kupoPort: 2442,
  postgresPort: 5432,
  postgresUser: "synthetic",
  postgresPassword: "synthetic",
  postgresDatabase: "synthetic",
  cardanoImage: "synthetic",
  postgresImage: "synthetic",
  portOffset: 0,
};

it.each([-4000, 30000, 0.5])(
  "refuses invalid declared port offset %s",
  (portOffset) => {
    expect(() => servicePorts({ ...run, portOffset })).toThrow(
      "valid TCP ports",
    );
  },
);

it("refuses a public-reader binding that collides with a recorded run service", () => {
  expect(() => servicePorts({ ...run, kupoPort: 7406 })).toThrow(
    "must not overlap",
  );
});

it("reserves separate listeners for four operators, a replica and seven DA members", () => {
  const ports = servicePorts(run, 7, 3);
  const listeners = [
    ports.nodeHttp,
    ports.mgNodeHttp,
    ports.nodeMetrics,
    ports.producerLibp2p,
    ports.retainedLibp2p,
    ...[2, 3, 4].flatMap((node) => Object.values(furtherNodePorts(run, node))),
    ...Array.from({ length: 7 }, (_, i) => [
      ports.committeeApi(i),
      ports.committeeLibp2p(i),
    ]).flat(),
  ];
  expect(new Set(listeners).size).toBe(listeners.length);
});

it.each([3004, 39026])(
  "checks the expanded topology against recorded port %s",
  (kupoPort) => {
    expect(() => servicePorts({ ...run, kupoPort }, 7, 3)).toThrow(
      "must not overlap",
    );
  },
);
