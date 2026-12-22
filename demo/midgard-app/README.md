# midgard-app

The public website for a Midgard network, in one Node process:

- **Wallet**: connect a CIP-30 Cardano wallet, get test ada, move funds to
  Midgard, send, and move funds back, with the live state of each.
- **Explorer**: blocks, transactions and addresses, and one search box.
- **Status**: whether the network makes blocks and processes moves.
- **How it works**: what happens to moved funds, the RPC endpoint and snippets.

The browser reads a public `mg-node` directly, which must run with `--archive`:
the transaction lists, and transactions once they are final, come from it alone.
This server serves the site and does what a browser cannot: it builds unsigned
Cardano transactions against a private Kupo and Ogmios (or Blockfrost), and it
pays the faucet.

## Keys

A Cardano wallet cannot sign a Midgard transaction, so a user's Midgard account
has its own ed25519 key. The browser derives it with HKDF from one wallet
signature over a fixed message that names this site and this deployment
(`src/web/account-message.ts`, `src/web/chain/account.ts`). The site asks for
that signature twice when an account is first opened and refuses a wallet whose
two answers differ, because a key that changes would strand the funds.

**`MIDGARD_APP_ORIGIN` and the deployment are part of the message.** Serving the
same deployment from another origin gives every user a different, empty account.
Choose the origin before anybody uses the site.

The key never leaves the browser, and the server holds none but the faucet's.
The user can download it from the account menu.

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

## Work on it

`src/server` is the process, `src/web` the site, `src/shared/api.ts` the
requests between them. Everything that needs the transaction code is in
`src/web/chain`, which the site loads on first use, so the explorer and the home
page open without its several megabytes. Import it only through
`src/web/load-chain.ts`.
