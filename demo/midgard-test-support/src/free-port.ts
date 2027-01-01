import { randomInt } from "node:crypto";
import { createServer } from "node:net";

// Below the range Linux (32768) and the IANA convention (49152) hand to
// outgoing connections and to a bind on port 0. A port picked here cannot be
// taken as some other socket's ephemeral port between its release and the
// caller's own bind, which a port obtained from port 0 can.
const FIRST_PORT = 20_000;
const END_PORT = 32_768;
const ATTEMPTS = 64;

const bindsOnLoopback = (port: number): Promise<boolean> =>
  new Promise((resolve, reject) => {
    const server = createServer();
    server.once("error", (error: NodeJS.ErrnoException) => {
      if (error.code === "EADDRINUSE") resolve(false);
      else reject(error);
    });
    server.listen(port, "127.0.0.1", () => {
      server.close((error) => {
        if (error !== undefined) reject(error);
        else resolve(true);
      });
    });
  });

/**
 * A loopback TCP port that was free a moment ago: picked at random outside
 * the ephemeral range, bound on 127.0.0.1 and released before it resolves.
 */
export const freeLoopbackPort = async (): Promise<number> => {
  for (let attempt = 0; attempt < ATTEMPTS; attempt += 1) {
    const port = randomInt(FIRST_PORT, END_PORT);
    if (await bindsOnLoopback(port)) return port;
  }
  throw new Error("no free loopback TCP port");
};
