// fixture-path: mg-sequencer/src/index.commands-node.ts
declare const program: { command(name: string): void };

// ruleid: midgard/node-cli-operator-commands-only
program.command("stress-wallets");

// ok: midgard/node-cli-operator-commands-only
program.command("start");
