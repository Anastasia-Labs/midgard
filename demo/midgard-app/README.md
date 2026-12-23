# midgard-app

The public start page of a Midgard network, in one Node process:

- **Start page**: what Midgard is, with its latest blocks as they settle.
- **Faucet**: test ada for a Cardano address.
- **Status**: whether the network makes blocks and processes moves.
- **How it works**: what happens to moved funds, the RPC endpoint and snippets.

The wallet and the explorer are sites of their own; this one links to them.
The browser reads a public `mg-node` directly, which must run with `--archive`
for the latest transactions. This server serves the site, reads Cardano's tip
and pays the faucet, through a private Kupo and Ogmios or Blockfrost.

## Run it

```bash
node scripts/contrib.mjs build --package @al-ft/midgard-app
node demo/midgard-app/dist/server/main.js --help   # every setting
```

The process speaks plain HTTP and belongs behind an ingress that terminates TLS.
Give it a socket only that ingress can open (`MIDGARD_APP_SOCKET`); the ingress
must overwrite `X-Midgard-Client-IP` with its client's address, which the
faucet's per-client limit reads. A public stack does all of this when its
`public.site` is set (`docs-site/content/docs/operators/node/preprod-public-deploy.mdx`).
On a TCP port the header is ignored, so behind a proxy every visitor would be one
client, with one payment a day between them.

The faucet stays off, and the site links Cardano's own, until
`MIDGARD_APP_FAUCET_SEED_FILE` names a seed phrase. Use a wallet that does
nothing else, at an address Kupo indexes. Keep the ledger file on a durable
volume: it is what makes the limits hold across a restart.

`Dockerfile` builds the image like the other services' images
(`docs/deployment-release-tooling.md`, "Runtime images"). `/var/lib/midgard-app`
is writable for the faucet's ledger.

`src/server` is the process, `src/web` the site, `src/shared/api.ts` what they
say to each other.
