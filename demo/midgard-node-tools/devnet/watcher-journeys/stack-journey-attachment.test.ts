import { createServer, type Server } from "node:http";
import type { AddressInfo } from "node:net";

import { afterEach, describe, expect, it } from "vitest";

import { successorTransfer } from "./honest-successor.transfer.js";
import { stackJourneyNode } from "./stack-journey-attachment.js";

const TX_ID = "ab".repeat(32);
const OWNER = "addr_test1vrr2azpjfea6jla6fghrez0u8dkywt6sv6fhkpms5u3f3ugp5v3h4";

const servers: Server[] = [];
afterEach(async () => {
  await Promise.all(
    servers
      .splice(0)
      .map((server) => new Promise((done) => server.close(() => done(null)))),
  );
});

/** A node that serves only `paths`, and records every request it was sent. */
const node = async (paths: Readonly<Record<string, object>>) => {
  const requests: string[] = [];
  const server = createServer((request, response) => {
    const path = new URL(request.url!, "http://node").pathname;
    requests.push(`${request.method!} ${path}`);
    request.resume();
    request.on("end", () => {
      const body = paths[path];
      response.writeHead(body === undefined ? 404 : 200, {
        "content-type": "application/json",
      });
      response.end(JSON.stringify(body ?? { error: "Endpoint not found" }));
    });
  });
  servers.push(server);
  await new Promise<void>((done) => server.listen(0, "127.0.0.1", done));
  const { port } = server.address() as AddressInfo;
  return { endpoint: `http://127.0.0.1:${port.toString()}`, requests };
};

describe("a stack journey's node", () => {
  it("reads the ledger from the stack's replica and submits to the node itself", async () => {
    const sequencer = await node({
      "/submit": { txId: TX_ID, status: "accepted" },
    });
    const replica = await node({
      "/utxos": { utxos: [], nextCursor: null },
      "/tx-status": { txId: TX_ID, status: "accepted" },
    });
    const ours = stackJourneyNode({
      endpoint: sequencer.endpoint,
      readEndpoint: replica.endpoint,
    });

    expect(await ours.ledger.utxos(OWNER)).toEqual([]);
    await ours.ledger.submitTransfer("00", TX_ID);
    const transfer = successorTransfer({
      directory: "/unused",
      nodeEndpoint: ours.endpoint,
      readEndpoint: ours.readEndpoint,
      ledger: ours.ledger,
      ledgerOwner: { seedPhrase: "", address: OWNER },
      network: "Custom",
      transferLovelace: 1n,
    });
    expect((await transfer.txStatus(TX_ID)).status).toBe("accepted");

    expect(replica.requests).toEqual(["GET /utxos", "GET /tx-status"]);
    expect(sequencer.requests).toEqual(["POST /submit"]);
  });

  it("reads and submits at one endpoint where the node serves both", async () => {
    const both = await node({
      "/utxos": { utxos: [], nextCursor: null },
      "/submit": { txId: TX_ID, status: "accepted" },
    });
    const ours = stackJourneyNode({ endpoint: both.endpoint });

    expect(ours.readEndpoint).toBe(both.endpoint);
    await ours.ledger.utxos(OWNER);
    await ours.ledger.submitTransfer("00", TX_ID);

    expect(both.requests).toEqual(["GET /utxos", "POST /submit"]);
  });
});
