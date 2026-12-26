# lucid-midgard

Midgard-native L2 transaction builder primitives inspired by lucid-evolution.
The library builds and signs Midgard native canonical transaction bytes; it does
not build or submit Cardano transactions.

## Requirements

Node.js 24 or newer, and TypeScript 5.8 or newer for CommonJS consumers.
Browser bundlers (Vite, Next.js, esbuild) import zero `node:*` built-ins, but currently require a global `Buffer` polyfill (e.g. `buffer` or `vite-plugin-node-polyfills`).

## Quickstart

The endpoint is an mg-node, which serves reads, evaluation and submit.

```ts
import {
  LucidMidgard,
  MidgardNodeProvider,
  walletFromExternalSigner,
} from "@al-ft/lucid-midgard";

const provider = await MidgardNodeProvider.create({
  endpoint: "http://127.0.0.1:3002",
});

const midgard = await LucidMidgard.new(provider, {
  network: "Preview",
  networkId: 0,
});

midgard.selectWallet.fromExternalSigner(
  walletFromExternalSigner({
    address,
    keyHash,
    signBodyHash,
  }),
);

const tx = await midgard
  .newTx()
  .pay.ToAddress(destination, { lovelace: 2_000_000n })
  .complete();

const signed = await tx.sign.withWallet().complete();
const submitted = await signed.submit();
await submitted.awaitStatus({ until: "accepted" });
```

## Provider Contract

Use `MidgardProvider` or `MidgardNodeProvider`. A provider must expose Midgard
UTxOs, Midgard native transaction submission, transaction status, protocol fee
parameters, and `GET /protocol-info` facts. The canonical V1 profile requires
the exact V1 consensus limits and exactly `PlutusV3` and `MidgardV1` in
`supportedScriptLanguages`, as defined by `MIDGARD_SUPPORTED_SCRIPT_LANGUAGES`
in `@al-ft/midgard-core/codec`.

`MidgardNodeProvider.create(...)` fails closed when protocol info is unavailable
or malformed. It has no fallback protocol configuration. Provider diagnostics
are visible through `provider.diagnostics()` and `midgard.config()`.

## Provider Switching And UTxO Overrides

`midgard.switchProvider(provider, expectations)` validates network, native
transaction version, API version, and protocol diagnostics before replacing the
active provider. `overrideUTxOs(utxos)` and `clearUTxOOverrides()` let tests,
offline flows, and controlled callers provide selected-wallet inputs without
silently changing provider state.

Convenience methods include `currentSlot`, `utxosAt`, `utxosAtWithUnit`,
`utxoByUnit`, `utxosByOutRef`, `datumOf`, `txStatus`, and `awaitTx`.

## Builder Surface

The canonical V1 builder supports pubkey and script inputs, reference inputs
and scripts, ordinary and protected outputs, redeemers, observers, receive
redeemers, mint and burn, required signers, validity intervals, composition,
local chaining, signing, and submission. The fluent surface includes
`collectFrom`, `readFrom`, `pay.ToAddress`, `pay.ToProtectedAddress`,
`mintAssets`, `mint`, `observe`, `receiveRedeemer`, `addSigner`,
`addSignerKey`, `validFrom`, `validTo`, `setMinFee`, `compose`, `complete`,
`completeSafe`, `completeProgram`, `chain`, `chainSafe`, and `chainProgram`.

`setMinFee` is a fee floor. Provider fee policy remains authoritative for
balanced transactions unless the caller supplies an explicit `feePolicy`.

## Observer Validators

Attach an observer validator and bind its hash to a redeemer:

```ts
const tx = await midgard
  .newTx()
  .attach.ObserverValidator({ language: "MidgardV1", script })
  .observe(observerHash, redeemer)
  .complete();
```

Non-native script byte arguments contain the stored script: one CBOR byte
string wrapping the Flat program. The builder preserves those bytes for script
identity and carries them in the transaction witness or reference output.
Admission and replay use those carried bytes; dispute tooling derives CEK
material locally when it needs a trace.

## Partial Signing

Signing verifies witnesses against `computeMidgardNativeTxId(nativeTx)`,
the hash of the compact transaction body. Detached partial bundles are bound to
one transaction id/body hash.

```ts
const bundleA = await tx.sign.withWallet(walletA).partial();
const bundleB = await tx.sign.withPrivateKey(privateKeyB).partial();
const signed = tx.assemble([bundleA, bundleB]);
if (!("submit" in signed)) {
  throw new Error("The assembled transaction still needs witnesses");
}
```

`PartiallySignedTx` is non-submit-capable. The sign builder also exposes
`complete`, `completeSafe`, and `completeProgram` for direct construction of a
fully witnessed transaction when the supplied witnesses are complete.

## Local Chaining

`chain()` returns the updated wallet inputs, all outputs in body order and the
completed transaction. Build a child immediately using an output owned by the
selected wallet that covers both the payment and the fee. An empty preset
keeps the builder from selecting other funds from a stale wallet snapshot.

```ts
const [, produced, firstTx] = await first.chain();
const secondTx = await midgard
  .newTx()
  .collectFrom([produced[0]!])
  .pay.ToAddress(nextAddress, { lovelace: 1_000_000n })
  .complete({ presetWalletInputs: [] });
```

For automatic coin selection, pass the first result of `chain()` as
`presetWalletInputs` and omit `collectFrom`. For scripts, the builder includes
local outputs it spends or reads in automatic budget evaluation. Outputs from
`CompleteTx.producedOutputs()` work the same way.

Sign both transactions. Await the parent's `submit()` response before submitting
the child and stop on rejection. Check both statuses. A `202` means queued.

If a transaction reads a wallet input with `readFrom`, the wallet can still
spend it later. To order that spend after the reader, spend or reference an
output of the reader, or wait for the reader's acceptance first.

## Safe And Effect APIs

Promise APIs throw structured `LucidMidgardError` subclasses. Safe APIs return
`{ ok: true, value } | { ok: false, error }`. Program APIs return lazy
`Effect` values and perform no provider or wallet work until run.

```ts
const safe = await tx.submitSafe();
const program = tx.awaitStatusProgram({
  until: "committed",
  timeoutMs: 30_000,
});
```

Promise-style callers should catch `LucidMidgardError` subclasses and log
`error.toJSON()` where available. Safe-result and Effect examples in
`examples/usage.ts` preserve the structured error code instead of converting
failures into strings or booleans.

## Admission

`submit` returns `SubmittedTx` with admission metadata. Admission is not
validation acceptance: the node holds the transaction in memory until it has
judged it, and a node that restarts first forgets it. Use `status` or
`awaitStatus` to observe `queued`, `accepted`, `rejected`, and `committed`
states; a status read that finds an acknowledged transaction `not_found`
submits it again once. Rejected status preserves node reject codes and details. Provider submission posts the mandatory canonical V1
proof-submission envelope, containing transaction CBOR and authenticated
program material, to `/submit` with
`Content-Type: application/vnd.midgard.v1+cbor`.

## Protected Outputs

`pay.ToProtectedAddress(...)` constructs protected V1 outputs. Script payment
credentials, inline datums, and reference scripts remain authenticated through
the canonical output encoding and are validated at the same boundaries as
ordinary outputs.

## Runnable Examples

See [examples/usage.ts](./examples/usage.ts) for runnable in-memory examples
covering balanced transfers, provider switching, UTxO overrides, observer
construction, imports, composition, local chaining, signing, submission, status,
safe-result errors, and Effect errors.
