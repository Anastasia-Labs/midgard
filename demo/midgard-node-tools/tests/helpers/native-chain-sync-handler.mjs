// The node behind the watcher's fake node transport. Every chain-sync open
// follows `options.mode`. Taken steps and closed streams
// are appended to `options.journal` so a test can see what the node was asked.
// SIGUSR1 fails every open stream, as a lost node connection would.
import { appendFileSync, writeFileSync } from "node:fs";

const hash = (byte) => byte.repeat(32);
const tip = { point: { slot: 103, hash: hash("44") }, blockNo: 12 };
const forward = {
  point: { slot: 101, hash: hash("bb") },
  blockNo: 10,
  blockType: 6,
  prevHash: hash("aa"),
  tip,
  block: Uint8Array.from([0x80]),
};

export default (options, controls) => {
  const journal = (line) => appendFileSync(options.journal, `${line}\n`);
  writeFileSync(options.pidFile, String(process.pid));
  const later = (ms, action) => setTimeout(action, ms);
  const open = new Set();
  process.on("SIGUSR1", () => {
    for (const stream of open)
      stream.fail("node_connection_lost", "fake fault");
    open.clear();
  });

  return {
    hello: ({ networkMagic }) => {
      if (networkMagic !== options.magic)
        return {
          fatal: {
            code: "node_handshake_failed",
            message: "network magic differs",
            status: 69,
          },
        };
      return undefined;
    },
    openStream: async ({ points }, stream) => {
      const step = options.mode;
      journal(`step ${step}`);
      open.add(stream);
      stream.onClose(() => {
        open.delete(stream);
        journal("closed");
      });
      if (step === "no_ready") return await new Promise(() => {});
      const intersection = points[0];
      if (intersection === "origin") {
        if (step === "first_block_at_slot_zero")
          stream.rollForward({
            ...forward,
            point: { slot: 0, hash: hash("bb") },
            blockNo: 0,
            prevHash: null,
          });
        return { intersection, tip };
      }
      switch (step) {
        case "runtime_failure":
          later(25, () =>
            stream.fail(
              "node_connection_lost",
              "actual underlying socket failure",
            ),
          );
          break;
        case "crash":
          later(50, () => controls.exit(23));
          break;
        case "reordered":
          stream.rollForward({ ...forward, prevHash: hash("cc") });
          break;
        case "first_slot_regression":
          stream.rollForward({
            ...forward,
            point: { ...forward.point, slot: 99 },
          });
          break;
        default: {
          stream.rollForward(forward);
          const below = step === "below_intersection";
          stream.rollBackward({
            point: {
              slot: below ? 90 : 100,
              hash: ["unknown_rollback", "below_intersection"].includes(step)
                ? hash("dd")
                : hash("aa"),
            },
            tip,
          });
          if (below)
            stream.rollForward({
              ...forward,
              point: { slot: 91, hash: hash("ee") },
              prevHash: hash("dd"),
              blockNo: 9,
            });
        }
      }
      return { intersection, tip };
    },
  };
};
