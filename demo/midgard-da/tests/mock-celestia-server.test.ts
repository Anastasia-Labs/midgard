import { appendFileSync, existsSync, mkdtempSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";

import { afterEach, describe, expect, it } from "vitest";

import {
  shareCommitmentV0,
  userNamespaceV0,
} from "../src/engine/celestia-commitment.js";
import {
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

const makeBlob = (namespace: Buffer, data: Buffer) => ({
  namespace: namespace.toString("base64"),
  data: data.toString("base64"),
  share_version: 0,
  commitment: shareCommitmentV0(namespace, data).toString("base64"),
  index: -1,
});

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

  it("serves 405 on GET and 401 on bad auth", async () => {
    const server = trackServer(
      new MockCelestiaServer({ authToken: "secret-token" }),
    );
    const url = await server.start();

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
          method: "header.NetworkHead",
          params: { unexpected: true },
        }),
      })
    ).json()) as JsonRpcResponse;
    expect(badParamsType.id).toBe(7);
    expect(badParamsType.error?.code).toBe(-32600);

    // Method not found (-32601)
    expect((await rpc(url, "blob.DoesNotExist")).error?.code).toBe(-32601);

    // Wrong param count / invalid submit payloads (-32602)
    expect((await rpc(url, "header.NetworkHead", [1])).error?.code).toBe(
      -32602,
    );
    const validBlob = makeBlob(NS_A, Buffer.from("hello"));
    const invalidSubmits: readonly [unknown, unknown][] = [
      [[], {}],
      [[{ ...validBlob, data: "not!base64!" }], {}],
      [[{ ...validBlob, data: "" }], {}],
      [[makeBlob(NS_A, Buffer.alloc(33, 0xaa))], {}],
      [[{ ...validBlob, share_version: 1 }], {}],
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

  it("serves submitted blobs and withholds, corrupts and restores them", async () => {
    const server = trackServer(new MockCelestiaServer());
    const url = await server.start();

    const data1 = Buffer.alloc(600, 0x11); // > 1 share
    const data2 = Buffer.from("second-blob");
    const blob1 = makeBlob(NS_A, data1);
    const blob2 = makeBlob(NS_B, data2);

    const submit = await rpc(url, "blob.Submit", [[blob1, blob2], null]);
    expect(submit.result).toBe(2);
    expect(server.headHeight).toBe(2n);
    expect(server.blobCount).toBe(2);
    expect(server.totalBytes).toBe(data1.length + data2.length);
    expect(server.submitCount).toBe(1);

    const head = await rpc(url, "header.NetworkHead");
    expect(head.result).toMatchObject({ header: { height: "2" } });

    for (const blob of [blob1, blob2]) {
      const got = await rpc(url, "blob.Get", [
        2,
        blob.namespace,
        blob.commitment,
      ]);
      expect(got.result).toEqual({
        namespace: blob.namespace,
        data: blob.data,
        share_version: 0,
        commitment: blob.commitment,
      });
    }

    // Fault injection: withhold, corrupt, restore
    server.withholdBlob(2n, blob1.namespace, blob1.commitment);
    expect(
      (await rpc(url, "blob.Get", [2, blob1.namespace, blob1.commitment])).error
        ?.code,
    ).toBe(1);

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

  it("persists blobs and heights to dataDir across restarts and truncates partial journal tails safely", async () => {
    const dataDir = makeTempDir();
    const blob1 = makeBlob(NS_A, Buffer.from("persisted-height-2"));
    const blob2 = makeBlob(NS_B, Buffer.from("persisted-height-3"));

    const first = new MockCelestiaServer({ dataDir });
    const url1 = await first.start();
    expect((await rpc(url1, "blob.Submit", [[blob1], {}])).result).toBe(2);
    expect((await rpc(url1, "blob.Submit", [[blob2], {}])).result).toBe(3);
    await first.close();

    expect(existsSync(join(dataDir, "blobs.bin"))).toBe(true);
    expect(existsSync(join(dataDir, "index.jsonl"))).toBe(true);

    // Simulate an abrupt kill leaving a half-written journal line (no trailing newline)
    appendFileSync(
      join(dataDir, "index.jsonl"),
      '{"height":"4","blobs":[',
      "utf8",
    );

    const restarted = new MockCelestiaServer({ dataDir });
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
    expect(got1.result).toMatchObject({ data: blob1.data });
    expect(got2.result).toMatchObject({ data: blob2.data });

    const blob3 = makeBlob(NS_A, Buffer.from("post-restart"));
    expect((await rpc(url2, "blob.Submit", [[blob3], {}])).result).toBe(4);
    await restarted.close();

    // A second restart proves the partial tail was truncated before blob3 was appended
    const secondRestart = trackServer(new MockCelestiaServer({ dataDir }));
    const url3 = await secondRestart.start();
    expect(secondRestart.headHeight).toBe(4n);
    expect(secondRestart.blobCount).toBe(3);
    const got3 = await rpc(url3, "blob.Get", [
      4,
      blob3.namespace,
      blob3.commitment,
    ]);
    expect(got3.result).toMatchObject({ data: blob3.data });
  });

  it("parses CLI flags safely and runs with --auth-token-env", async () => {
    expect(parseMockCelestiaCliArgs(["--help"])).toEqual({ kind: "help" });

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
    expect(() => parseMockCelestiaCliArgs(["--bogus"])).toThrow(/Unknown/i);

    const dataDir = makeTempDir();
    const outChunks: string[] = [];
    const server = await runMockCelestiaCli(
      [
        "--listen",
        "127.0.0.1:0",
        "--auth-token-env",
        "TEST_CELESTIA_TOKEN",
        "--data-dir",
        dataDir,
      ],
      { TEST_CELESTIA_TOKEN: "super-secret-do-not-log" },
      {
        stdout: {
          write: (chunk: string | Uint8Array) => {
            outChunks.push(chunk.toString());
            return true;
          },
        },
        registerSignals: false,
      },
    );
    trackServer(server!);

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
  });
});
