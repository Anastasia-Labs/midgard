/**
 * Out-of-process runner for the maximum-depth CML work.
 *
 * Each maximum-depth operation runs in its own short-lived process, on Node's
 * default machine stack unless the caller sets one with `--stack-size`, so
 * every other suite's execution stays unchanged. `@lucid-evolution/cml` 0.1.2
 * reads the maximum on a stack below the 1,400 KB its 0.1.0 needed
 * (`cml-wasm-shadow-stack.test.ts`).
 *
 * Usage:  node [--stack-size=<kb>] cml-max-depth-child-v1.mjs <requestJsonPath>
 * Writes a single JSON object to stdout. Never throws out of `main`; failures
 * are reported as `{ ok: false, ... }` so the caller can assert on them.
 *
 * Request shapes (`bigint` values are encoded as `{"__bigint":"<decimal>"}`):
 *
 *   { "operation": "plutusDataParse",  "cmlMainPath": "...", "depth": 4043 }
 *   { "operation": "emulatorAdmission",
 *     "signedTxHex": "...", "expectedDatumHex": "...",
 *     "account": { "privateKey": "...", "address": "...",
 *                  "assets": { "lovelace": {"__bigint":"..."} } },
 *     "protocolParameters": { ... } }
 */
import { createRequire } from "node:module";
import { readFileSync } from "node:fs";

const require = createRequire(import.meta.url);

const reviveBigints = (value) => {
  if (Array.isArray(value)) return value.map(reviveBigints);
  if (value && typeof value === "object") {
    if (typeof value.__bigint === "string") return BigInt(value.__bigint);
    return Object.fromEntries(
      Object.entries(value).map(([key, entry]) => [key, reviveBigints(entry)]),
    );
  }
  return value;
};

const unaryConstructorDataCborHex = (depth) =>
  "d8799f".repeat(depth) + "00" + "ff".repeat(depth);

const describeFailure = (cause) => ({
  ok: false,
  errorName: cause && cause.constructor ? cause.constructor.name : typeof cause,
  message: String(cause && cause.message ? cause.message : cause).slice(0, 240),
});

const main = async () => {
  const request = reviveBigints(
    JSON.parse(readFileSync(process.argv[2], "utf8")),
  );

  if (request.operation === "plutusDataParse") {
    const CML = require(request.cmlMainPath);
    const started = process.hrtime.bigint();
    const data = CML.PlutusData.from_cbor_hex(
      unaryConstructorDataCborHex(request.depth),
    );
    const roundTripHex = data.to_cbor_hex();
    const canonicalHex = data.to_canonical_cbor_hex();
    const hashHex = Buffer.from(
      CML.hash_plutus_data(data).to_raw_bytes(),
    ).toString("hex");
    return {
      ok: true,
      operation: request.operation,
      depth: request.depth,
      roundTripIsInput:
        roundTripHex === unaryConstructorDataCborHex(request.depth),
      canonicalEqualsRoundTrip: canonicalHex === roundTripHex,
      hashHex,
      elapsedMs: Number(process.hrtime.bigint() - started) / 1e6,
    };
  }

  if (request.operation === "emulatorAdmission") {
    // Resolved from this file's directory so it picks up exactly the
    // `@lucid-evolution/lucid` (and therefore exactly the CML wasm) that the
    // midgard-validation suites use.
    const { Emulator } = await import("@lucid-evolution/lucid");
    const account = { seedPhrase: "", ...request.account };
    const emulator = new Emulator([account], request.protocolParameters);
    const started = process.hrtime.bigint();
    const txHash = await emulator.submitTx(request.signedTxHex);
    const confirmed = await emulator.awaitTx(txHash);
    const utxos = await emulator.getUtxos(account.address);
    const admitted = utxos.filter((utxo) => utxo.txHash === txHash);
    return {
      ok: true,
      operation: request.operation,
      signedBytes: request.signedTxHex.length / 2,
      maxTxSize: request.protocolParameters.maxTxSize,
      withinMaxTxSize:
        request.signedTxHex.length / 2 <= request.protocolParameters.maxTxSize,
      txHash,
      confirmed,
      admittedOutputCount: admitted.length,
      emulatorReturnedExactDatum:
        admitted.length === 1 && admitted[0].datum === request.expectedDatumHex,
      returnedDatumBytes:
        admitted.length === 1 && typeof admitted[0].datum === "string"
          ? admitted[0].datum.length / 2
          : null,
      elapsedMs: Number(process.hrtime.bigint() - started) / 1e6,
    };
  }

  throw new Error(`unknown operation: ${String(request.operation)}`);
};

main()
  .then((result) => {
    process.stdout.write(JSON.stringify(result));
  })
  .catch((cause) => {
    process.stdout.write(JSON.stringify(describeFailure(cause)));
  });
