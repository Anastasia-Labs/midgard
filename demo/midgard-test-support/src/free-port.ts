import { createServer } from "node:net";

/**
 * A loopback TCP port that was free a moment ago: bound on 127.0.0.1 with
 * port 0, read, and released before it resolves.
 */
export const freeLoopbackPort = (): Promise<number> =>
  new Promise((resolve, reject) => {
    const server = createServer();
    server.once("error", reject);
    server.listen(0, "127.0.0.1", () => {
      const address = server.address();
      server.close((error) => {
        if (error !== undefined) reject(error);
        else if (address === null || typeof address === "string")
          reject(new Error("no loopback TCP address"));
        else resolve(address.port);
      });
    });
  });
