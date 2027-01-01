# midgard-app

The public start page of a Midgard network, in one Node process:

- **Start page**: what Midgard is, with its latest blocks as they settle.
- **Status**: whether the network makes blocks and processes moves.
- **How it works**: what happens to moved funds, the RPC endpoint and snippets.

The wallet and the explorer are sites of their own; this one links to them, and
to Cardano's Preprod faucet for test ada.
The browser reads a public `mg-node` directly, which must run with `--archive`
for the latest transactions. This server serves the site and reads Cardano's
tip, through a private Kupo and Ogmios or Blockfrost. It holds no key.

## Run it

```bash
node scripts/contrib.mjs build --package @al-ft/midgard-app
node demo/midgard-app/dist/server/main.js --help   # every setting
```

The process speaks plain HTTP and belongs behind an ingress that terminates TLS.
On the same host, give it a socket only that ingress can open
(`MIDGARD_APP_SOCKET`). A public stack does this when its `public.site` is set
(`docs-site/content/docs/operators/node/preprod-public-deploy.mdx`).

`Dockerfile` builds the image like the other services' images
(`docs/deployment-release-tooling.md`, "Runtime images").

`src/server` is the process, `src/web` the site, `src/shared/api.ts` what they
say to each other.
