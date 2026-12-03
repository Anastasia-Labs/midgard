import { appendFileSync, existsSync, mkdtempSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { PassThrough } from "node:stream";

import { afterEach, describe, expect, it } from "vitest";

import {
  shareCommitment,
  sharesForBlob,
  userNamespaceV0,
} from "../src/engine/celestia-commitment.js";
import {
  MOCK_CELESTIA_CLI_HELP,
  parseMockCelestiaCliArgs,
  runMockCelestiaCli,
} from "../src/testing/mock-celestia-cli.js";
import { MockCelestiaServer } from "../src/testing/mock-celestia-server.js";

type JsonRpcResponse = {
  readonly jsonrpc: string;
  readonly id: unknown;
  readonly result?: unknown;
  readonly error?: { readonly code: number; readonly message: string };
};

const NS_A = userNamespaceV0(Buffer.from("midgard-a", "utf8"));
const NS_B = userNamespaceV0(Buffer.from("midgard-b", "utf8"));
const SIGNER_20 = Buffer.alloc(20, 0x42);

const makeBlob = (
  namespace: Buffer,
  data: Buffer,
  opts: { readonly shareVersion?: 0 | 1; readonly signer?: Buffer } = {},
) => {
  const shareVersion = opts.shareVersion ?? 0;
  const commitment = shareCommitment(
    namespace,
    data,
    shareVersion,
    opts.signer,
  );
  return {
    namespace: namespace.toString("base64"),
    data: data.toString("base64"),
    share_version: shareVersion,
    commitment: commitment.toString("base64"),
    index: -1,
    ...(opts.signer !== undefined
      ? { signer: opts.signer.toString("base64") }
      : {}),
  };
};

const rpc = async (
  url: string,
  method: string,
  params: readonly unknown[] = [],
  authToken?: string,
): Promise<JsonRpcResponse> => {
  const headers: Record<string, string> = {
    "content-type": "application/json",
  };
  if (authToken !== undefined) {
    headers.authorization = `Bearer ${authToken}`;
  }
  const res = await fetch(url, {
    method: "POST",
    headers,
    body: JSON.stringify({ jsonrpc: "2.0", id: 1, method, params }),
  });
  expect(res.status).toBe(200);
  return (await res.json()) as JsonRpcResponse;
};

describe("MockCelestiaServer", () => {
  const servers: MockCelestiaServer[] = [];
  const tempDirs: string[] = [];

  const trackServer = (server: MockCelestiaServer): MockCelestiaServer => {
    servers.push(server);
    return server;
  };

  const makeTempDir = (): string => {
    const dir = mkdtempSync(join(tmpdir(), "midgard-celestia-mock-"));
    tempDirs.push(dir);
    return dir;
  };

  afterEach(async () => {
    while (servers.length > 0) {
      await servers.pop()!.close();
    }
    while (tempDirs.length > 0) {
      rmSync(tempDirs.pop()!, { recursive: true, force: true });
    }
  });

  it("serves /healthz, /readyz, 405 on GET /, 401 on bad auth, and 413 on oversized bodies", async () => {
    const server = trackServer(
      new MockCelestiaServer({
        authToken: "secret-token",
        maxRequestBytes: 256,
      }),
    );
    const url = await server.start();

    for (const path of ["/healthz", "/readyz"]) {
      const probe = await fetch(`${url}${path}`);
      expect(probe.status).toBe(200);
      expect(await probe.json()).toEqual({
        ok: true,
        headHeight: "1",
        blobCount: 0,
        totalBytes: 0,
        submitCount: 0,
      });
    }

    expect((await fetch(url)).status).toBe(405);

    const missingAuth = await fetch(url, {
      method: "POST",
      body: JSON.stringify({
        jsonrpc: "2.0",
        id: 1,
        method: "header.NetworkHead",
      }),
    });
    expect(missingAuth.status).toBe(401);
    expect(await missingAuth.text()).toContain("missing bearer token");

    const wrongAuth = await fetch(url, {
      method: "POST",
      headers: { authorization: "Bearer wrong-token" },
      body: JSON.stringify({
        jsonrpc: "2.0",
        id: 1,
        method: "header.NetworkHead",
      }),
    });
    expect(wrongAuth.status).toBe(401);
    expect(await wrongAuth.text()).toContain("invalid bearer token");

    const okHead = await rpc(url, "header.NetworkHead", [], "secret-token");
    expect(okHead.error).toBeUndefined();
    expect(okHead.result).toMatchObject({
      header: { height: "1", chain_id: "midgard-celestia-mock" },
      commit: { height: "1" },
    });

    const tooBig = await fetch(url, {
      method: "POST",
      headers: { authorization: "Bearer secret-token" },
      body: "x".repeat(512),
    });
    expect(tooBig.status).toBe(413);
  });

  it("enforces JSON-RPC v0.34.4 error codes, strict blob validation, submit options, and height bounds", async () => {
    const server = trackServer(new MockCelestiaServer({ maxBlobBytes: 32 }));
    const url = await server.start();

    // Parse error (-32700)
    const badJson = (await (
      await fetch(url, { method: "POST", body: "{not json" })
    ).json()) as JsonRpcResponse;
    expect(badJson.error?.code).toBe(-32700);

    // Invalid request (-32600)
    const nonObject = (await (
      await fetch(url, { method: "POST", body: "[]" })
    ).json()) as JsonRpcResponse;
    expect(nonObject.error?.code).toBe(-32600);

    const badParamsType = (await (
      await fetch(url, {
        method: "POST",
        body: JSON.stringify({
          jsonrpc: "2.0",
          id: 7,
          method: "header.LocalHead",
          params: { unexpected: true },
        }),
      })
    ).json()) as JsonRpcResponse;
    expect(badParamsType.id).toBe(7);
    expect(badParamsType.error?.code).toBe(-32600);

    // Method not found (-32601)
    expect((await rpc(url, "blob.DoesNotExist")).error?.code).toBe(-32601);

    // Wrong param count / invalid submit payloads (-32602)
    expect((await rpc(url, "header.LocalHead", [1])).error?.code).toBe(-32602);
    const validBlob = makeBlob(NS_A, Buffer.from("hello"));
    const invalidSubmits: readonly [unknown, unknown][] = [
      [[], {}],
      [[{ ...validBlob, data: "not!base64!" }], {}],
      [[{ ...validBlob, data: "" }], {}],
      [[makeBlob(NS_A, Buffer.alloc(33, 0xaa))], {}],
      [[{ ...validBlob, share_version: 2 }], {}],
      [
        [
          {
            ...validBlob,
            commitment: Buffer.alloc(32, 0xff).toString("base64"),
          },
        ],
        {},
      ],
      [[validBlob], { is_gas_price_set: true }],
      [[validBlob], { gas: -1 }],
    ];
    for (const submitParams of invalidSubmits) {
      expect((await rpc(url, "blob.Submit", submitParams)).error?.code).toBe(
        -32602,
      );
    }

    // Height bounds (APP_ERROR = 1)
    const zeroHeight = await rpc(url, "blob.Get", [
      0,
      validBlob.namespace,
      validBlob.commitment,
    ]);
    expect(zeroHeight.error?.code).toBe(1);
    const futureHeight = await rpc(url, "blob.Get", [
      99,
      validBlob.namespace,
      validBlob.commitment,
    ]);
    expect(futureHeight.error?.code).toBe(1);
    expect(futureHeight.error?.message).toContain("from the future");
  });

  it("computes running share-offset indices across share v0/v1 blobs and serves blob.GetAll & fault hooks", async () => {
    const server = trackServer(new MockCelestiaServer());
    const url = await server.start();

    const data1 = Buffer.alloc(600, 0x11); // > 1 share
    const data2 = Buffer.from("signed-blob-v1");
    const blob1 = makeBlob(NS_A, data1, { shareVersion: 0 });
    const blob2 = makeBlob(NS_B, data2, {
      shareVersion: 1,
      signer: SIGNER_20,
    });

    const submit = await rpc(url, "blob.Submit", [[blob1, blob2], null]);
    expect(submit.result).toBe(2);
    expect(server.headHeight).toBe(2n);
    expect(server.blobCount).toBe(2);
    expect(server.totalBytes).toBe(data1.length + data2.length);
    expect(server.submitCount).toBe(1);

    const localHead = await rpc(url, "header.LocalHead");
    expect(localHead.result).toMatchObject({ header: { height: "2" } });

    const got1 = await rpc(url, "blob.Get", [
      2,
      blob1.namespace,
      blob1.commitment,
    ]);
    const got2 = await rpc(url, "blob.Get", [
      2,
      blob2.namespace,
      blob2.commitment,
    ]);
    expect(got1.result).toMatchObject({
      index: 0,
      share_version: 0,
      data: blob1.data,
    });
    expect(got2.result).toMatchObject({
      index: sharesForBlob(data1.length, false),
      share_version: 1,
      signer: SIGNER_20.toString("base64"),
      data: blob2.data,
    });

    // blob.GetAll follows requested namespace order and returns null when empty
    const allOrdered = await rpc(url, "blob.GetAll", [
      2,
      [blob2.namespace, blob1.namespace],
    ]);
    expect(allOrdered.result).toEqual([got2.result, got1.result]);

    const emptyAll = await rpc(url, "blob.GetAll", [
      2,
      [userNamespaceV0(Buffer.from("unused-ns")).toString("base64")],
    ]);
    expect(emptyAll.result).toBeNull();

    // Fault injection: withhold, corrupt, restore
    server.withholdBlob(2n, blob1.namespace, blob1.commitment);
    expect(
      (await rpc(url, "blob.Get", [2, blob1.namespace, blob1.commitment])).error
        ?.code,
    ).toBe(1);
    expect(
      (await rpc(url, "blob.GetAll", [2, [blob1.namespace]])).result,
    ).toBeNull();

    server.restoreBlob(2n, blob1.namespace, blob1.commitment);
    server.corruptBlob(
      2n,
      blob1.namespace,
      blob1.commitment,
      Buffer.from("bad"),
    );
    const corrupted = await rpc(url, "blob.Get", [
      2,
      blob1.namespace,
      blob1.commitment,
    ]);
    expect((corrupted.result as { data: string }).data).toBe(
      Buffer.from("bad").toString("base64"),
    );

    server.restoreBlob(2n, blob1.namespace, blob1.commitment);
    const restored = await rpc(url, "blob.Get", [
      2,
      blob1.namespace,
      blob1.commitment,
    ]);
    expect((restored.result as { data: string }).data).toBe(blob1.data);
  });

  it("supports non-blocking latencyMs and failNextSubmits fault injection", async () => {
    const server = trackServer(
      new MockCelestiaServer({ latencyMs: 80, failNextSubmits: 1 }),
    );
    const url = await server.start();
    const blob = makeBlob(NS_A, Buffer.from("delayed"));

    const failed = await rpc(url, "blob.Submit", [[blob], {}]);
    expect(failed.error?.code).toBe(1);
    expect(server.submitCount).toBe(0);

    const t0 = performance.now();
    const submitPromise = rpc(url, "blob.Submit", [[blob], {}]);
    // Concurrent read completes immediately without waiting for submit's latencyMs
    const headResult = await rpc(url, "header.NetworkHead");
    const headElapsed = performance.now() - t0;
    const submitResult = await submitPromise;
    const submitElapsed = performance.now() - t0;

    expect(headResult.result).toMatchObject({ header: { height: "1" } });
    expect(submitResult.result).toBe(2);
    expect(submitElapsed).toBeGreaterThanOrEqual(65);
    expect(headElapsed).toBeLessThan(submitElapsed);

    server.setFailNextSubmits(1);
    expect((await rpc(url, "blob.Submit", [[blob], {}])).error?.code).toBe(1);
  });

  it("persists blobs and heights to dataDir across restarts and ignores truncated journal tails", async () => {
    const dataDir = makeTempDir();
    const blob1 = makeBlob(NS_A, Buffer.from("persisted-height-2"));
    const blob2 = makeBlob(NS_B, Buffer.from("persisted-height-3"), {
      shareVersion: 1,
      signer: SIGNER_20,
    });

    const first = new MockCelestiaServer({ dataDir });
    const url1 = await first.start();
    expect((await rpc(url1, "blob.Submit", [[blob1], {}])).result).toBe(2);
    expect((await rpc(url1, "blob.Submit", [[blob2], {}])).result).toBe(3);
    await first.close();

    expect(existsSync(join(dataDir, "blobs.bin"))).toBe(true);
    expect(existsSync(join(dataDir, "index.jsonl"))).toBe(true);

    // Simulate an abrupt kill leaving a half-written journal line
    appendFileSync(
      join(dataDir, "index.jsonl"),
      '{"height":"4","blobs":[',
      "utf8",
    );

    const restarted = trackServer(new MockCelestiaServer({ dataDir }));
    const url2 = await restarted.start();
    expect(restarted.headHeight).toBe(3n);
    expect(restarted.blobCount).toBe(2);
    expect(restarted.submitCount).toBe(2);

    const got1 = await rpc(url2, "blob.Get", [
      2,
      blob1.namespace,
      blob1.commitment,
    ]);
    const got2 = await rpc(url2, "blob.Get", [
      3,
      blob2.namespace,
      blob2.commitment,
    ]);
    expect(got1.result).toMatchObject({ data: blob1.data, index: 0 });
    expect(got2.result).toMatchObject({
      data: blob2.data,
      signer: SIGNER_20.toString("base64"),
    });

    const blob3 = makeBlob(NS_A, Buffer.from("post-restart"));
    expect((await rpc(url2, "blob.Submit", [[blob3], {}])).result).toBe(4);
  });

  it("parses CLI flags safely and runs with --auth-token-env and --stdin-watchdog", async () => {
    expect(parseMockCelestiaCliArgs(["--help"])).toEqual({ kind: "help" });
    expect(MOCK_CELESTIA_CLI_HELP).toContain("--auth-token-env");

    expect(() =>
      parseMockCelestiaCliArgs(["--auth-token-env", "MISSING_VAR"], {}),
    ).toThrow(/MISSING_VAR/);
    expect(() =>
      parseMockCelestiaCliArgs(["--auth-token-env", "EMPTY_VAR"], {
        EMPTY_VAR: "",
      }),
    ).toThrow(/EMPTY_VAR/);
    expect(() =>
      parseMockCelestiaCliArgs(["--listen", "127.0.0.1:99999"]),
    ).toThrow(/0..65535/);
    expect(() => parseMockCelestiaCliArgs(["--max-blob-bytes", "0"])).toThrow(
      /positive/,
    );
    expect(() => parseMockCelestiaCliArgs(["--bogus"])).toThrow(/Unknown/);

    const dataDir = makeTempDir();
    const outChunks: string[] = [];
    const stdin = new PassThrough();
    let exitCode: number | undefined;
    const exited = new Promise<number>((resolve) => {
      exitCode = undefined;
      void runMockCelestiaCli(
        [
          "--listen",
          "127.0.0.1:0",
          "--auth-token-env",
          "TEST_CELESTIA_TOKEN",
          "--data-dir",
          dataDir,
          "--stdin-watchdog",
        ],
        { TEST_CELESTIA_TOKEN: "super-secret-do-not-log" },
        {
          stdout: {
            write: (chunk: string | Uint8Array) => {
              outChunks.push(chunk.toString());
              return true;
            },
          },
          stdin,
          registerSignals: false,
          onExit: (code) => {
            exitCode = code;
            resolve(code);
          },
        },
      );
    });

    // Wait briefly for listening event line to be emitted
    const deadline = Date.now() + 2_000;
    while (outChunks.length === 0 && Date.now() < deadline) {
      await new Promise((r) => setTimeout(r, 10));
    }
    const line = outChunks.join("");
    expect(line).not.toContain("super-secret-do-not-log");
    const listening = JSON.parse(line) as {
      readonly event: string;
      readonly url: string;
      readonly auth: boolean;
      readonly persisted: boolean;
    };
    expect(listening).toMatchObject({
      event: "listening",
      auth: true,
      persisted: true,
    });

    const head = await rpc(
      listening.url,
      "header.NetworkHead",
      [],
      "super-secret-do-not-log",
    );
    expect(head.result).toMatchObject({ header: { height: "1" } });

    stdin.end();
    expect(await exited).toBe(0);
    expect(exitCode).toBe(0);
  });
});
