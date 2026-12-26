// The test creates lostPath after observing the tip and removes it to
// let a later sidecar reconnect. A pre-existing marker refuses the hello.
import { existsSync, watch } from "node:fs";
import { dirname } from "node:path";

import chainHandler from "./chain-handler.mjs";

export default (options, controls) => {
  const { lostPath } = options;
  if (existsSync(lostPath)) {
    return {
      hello: () => ({
        fatal: {
          code: "node_unreachable",
          message: "dial unix node.socket: connect: no such file",
          status: 69,
        },
      }),
    };
  }
  const watcher = watch(dirname(lostPath), { persistent: false }, () => {
    if (!existsSync(lostPath)) return;
    watcher.close();
    controls.fatal("node_connection_lost", "node socket closed", 69);
  });
  return chainHandler(options);
};
