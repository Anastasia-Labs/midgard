/**
 * The tools CLI's typed environment edge.
 *
 * Commands in this package take the environment as an injected `env`
 * parameter defaulting to `process.env`, so their parsing is testable without
 * mutating the real process. The reads the command wiring in `src/index.ts`
 * needs live here, in the same injectable shape.
 */

type L1KupmiosEnvironment = {
  readonly kupoUrl: string;
  readonly ogmiosUrl: string;
};

/**
 * The local Compose stack's loopback Kupo and Ogmios host ports
 * (`KUPO_PORT`, `OGMIOS_PORT`, defaulting as the Compose file publishes them);
 * the node itself reads neither.
 */
export const l1KupmiosEnvironment = (
  env: NodeJS.ProcessEnv = process.env,
): L1KupmiosEnvironment => ({
  kupoUrl: `http://127.0.0.1:${env.KUPO_PORT ?? "1442"}`,
  ogmiosUrl: `http://127.0.0.1:${env.OGMIOS_PORT ?? "1337"}`,
});

type StressNetwork = "Mainnet" | "Preprod";

/**
 * The network the L2 throughput stress run reports itself as targeting.
 *
 * Only `Mainnet` is recognized; every other value, including `Preview` and
 * `Custom`, reads as `Preprod`. That is the behaviour this had when it was
 * inlined, and it is preserved here rather than tightened, because the value
 * only labels a stress summary. It is stated explicitly so the narrowing is a
 * decision on the page instead of a silent `?:` in the middle of an options
 * object.
 */
export const stressNetworkFromEnvironment = (
  env: NodeJS.ProcessEnv = process.env,
): StressNetwork => (env.NETWORK === "Mainnet" ? "Mainnet" : "Preprod");
