/**
 * Vitest setup file (feasibility capture, lives outside the suite).
 *
 * Layers `Emulator.prototype.submitTx` and writes one JSON file per submitted
 * transaction that carries at least one Plutus redeemer: the signed CBOR, the
 * resolved inputs / reference inputs / collateral, the emulator clock, the
 * protocol values the evaluator used, and per redeemer the script it runs and
 * the blueprint title and parameters that script was applied from.
 *
 * Output: $CAPTURE_OUT_DIR/<test file basename>/<seq>-<txhash prefix>.json
 *
 * The title mapping does not import the SDK (the suite loads it from a per-run
 * bundle, so an import here could be a second module instance). The SDK keeps
 * every parameter application in a module-private
 * `WeakMap<blueprint, Map<key, BlueprintApplicationRecord>>`
 * (midgard-sdk/src/fraud-proof/contracts/blueprint-applications.ts); this file
 * observes `WeakMap.prototype.set` to learn those maps.
 */
import { createHash } from "node:crypto";
import { mkdirSync, readFileSync, writeFileSync } from "node:fs";
import { basename, join, resolve } from "node:path";

import {
  applyDoubleCborEncoding,
  CML,
  Emulator,
  type UTxO,
  utxoToCore,
  validatorToScriptHash,
} from "@lucid-evolution/lucid";
import { expect } from "vitest";

const outDir = process.env.CAPTURE_OUT_DIR;
const repoRoot = process.env.CAPTURE_REPO_ROOT;

// ---------------------------------------------------------------------------
// Blueprint application records, observed at the SDK's own recording boundary.

type ApplicationRecord = {
  readonly validatorTitle: string;
  readonly parameters: readonly {
    readonly title: string;
    readonly schemaRef?: string;
    readonly cborHex: string;
  }[];
  readonly appliedScriptCborHex: string;
};
type ParsedBlueprint = {
  readonly validators: readonly {
    readonly title: string;
    readonly compiledCode: string;
  }[];
};

const applicationMaps = new Map<
  Map<string, ApplicationRecord>,
  ParsedBlueprint
>();

const looksLikeBlueprint = (key: unknown): key is ParsedBlueprint =>
  typeof key === "object" &&
  key !== null &&
  Array.isArray((key as { validators?: unknown }).validators);

if (outDir !== undefined) {
  const originalSet = WeakMap.prototype.set;
  // eslint-disable-next-line no-extend-native
  WeakMap.prototype.set = function (key: object, value: unknown) {
    if (value instanceof Map && looksLikeBlueprint(key)) {
      applicationMaps.set(value as Map<string, ApplicationRecord>, key);
    }
    return originalSet.call(this, key, value);
  };
}

type RawBlueprint = {
  readonly validators: readonly {
    readonly title: string;
    readonly compiledCode: string;
    readonly hash: string;
  }[];
};
const knownBlueprintFiles = (): readonly (readonly [string, string])[] => [
  [
    "real",
    process.env.MIDGARD_REAL_BLUEPRINT_PATH ??
      resolve(repoRoot ?? ".", "onchain/plutarch/plutus.json"),
  ],
  [
    "always-succeeds",
    resolve(
      repoRoot ?? ".",
      "demo/mg-sequencer/blueprints/always-succeeds/plutus.json",
    ),
  ],
];
let rawBlueprints:
  | readonly {
      label: string;
      path: string;
      sha256: string;
      byTitle: Map<string, { compiledCode: string; hash: string }>;
    }[]
  | undefined;
const loadRawBlueprints = () => {
  if (rawBlueprints === undefined) {
    rawBlueprints = knownBlueprintFiles().flatMap(([label, path]) => {
      try {
        const bytes = readFileSync(path);
        const raw = JSON.parse(bytes.toString("utf8")) as RawBlueprint;
        return [
          {
            label,
            path,
            sha256: createHash("sha256").update(bytes).digest("hex"),
            byTitle: new Map(
              raw.validators.map((v) => [
                v.title,
                { compiledCode: v.compiledCode, hash: v.hash },
              ]),
            ),
          },
        ];
      } catch {
        return [];
      }
    });
  }
  return rawBlueprints;
};

/** Which blueprint file a parsed blueprint's validator comes from. */
const classify = (blueprint: ParsedBlueprint, title: string) => {
  const compiled = blueprint.validators.find(
    (v) => v.title === title,
  )?.compiledCode;
  for (const raw of loadRawBlueprints()) {
    const entry = raw.byTitle.get(title);
    if (entry !== undefined && entry.compiledCode === compiled)
      return {
        blueprint: raw.label,
        blueprintPath: raw.path,
        blueprintSha256: raw.sha256,
        unappliedHash: entry.hash,
      };
  }
  return {
    blueprint: "unknown",
    blueprintPath: null,
    blueprintSha256: null,
    unappliedHash: null,
  };
};

const hashOfApplied = new Map<string, string>();
const scriptHashOf = (doubleEncoded: string): string => {
  let hash = hashOfApplied.get(doubleEncoded);
  if (hash === undefined) {
    hash = validatorToScriptHash({ type: "PlutusV3", script: doubleEncoded });
    hashOfApplied.set(doubleEncoded, hash);
  }
  return hash;
};

/** Every application record whose applied script has `scriptHash`. */
const applicationsFor = (scriptHash: string, scriptCbor: string | null) => {
  const wanted =
    scriptCbor === null ? null : applyDoubleCborEncoding(scriptCbor);
  const found = [];
  const seen = new Set<string>();
  for (const [records, blueprint] of applicationMaps) {
    for (const record of records.values()) {
      const same =
        wanted !== null
          ? record.appliedScriptCborHex === wanted
          : scriptHashOf(record.appliedScriptCborHex) === scriptHash;
      if (!same) continue;
      const origin = classify(blueprint, record.validatorTitle);
      const key = JSON.stringify([
        origin.blueprint,
        record.validatorTitle,
        record.parameters.map((p) => p.cborHex),
      ]);
      if (seen.has(key)) continue;
      seen.add(key);
      found.push({
        ...origin,
        title: record.validatorTitle,
        parameters: record.parameters.map((p) => ({
          title: p.title,
          schemaRef: p.schemaRef ?? null,
          cborHex: p.cborHex,
        })),
      });
    }
  }
  return found;
};

// ---------------------------------------------------------------------------
// Transaction reading.

type Entry = { utxo: UTxO; spent: boolean };
type EmulatorInternals = Emulator & {
  mempool: Record<string, Entry>;
  slot: number;
  time: number;
  blockHeight: number;
};

const resolveOutRef = async (
  emulator: EmulatorInternals,
  txHash: string,
  outputIndex: number,
) => {
  const [confirmed] = await emulator.getUtxosByOutRef([{ txHash, outputIndex }]);
  if (confirmed !== undefined)
    return { utxo: confirmed, from: "ledger" as const };
  const pending = emulator.mempool[txHash + outputIndex.toString()];
  if (pending !== undefined)
    return { utxo: pending.utxo, from: "mempool" as const };
  return undefined;
};

const describeAddress = (bech32: string) => {
  const address = CML.Address.from_bech32(bech32);
  const payment = address.payment_cred();
  const staking = address.staking_cred();
  const credential = (cred: CML.Credential | undefined) =>
    cred === undefined
      ? null
      : cred.kind() === CML.CredentialKind.Script
        ? { type: "Script", hash: cred.as_script()!.to_hex() }
        : { type: "Key", hash: cred.as_pub_key()!.to_hex() };
  return {
    bech32,
    hex: address.to_hex(),
    payment: credential(payment),
    staking: credential(staking),
  };
};

const describeUtxo = (
  resolved: { utxo: UTxO; from: "ledger" | "mempool" } | undefined,
  txHash: string,
  outputIndex: number,
) => {
  if (resolved === undefined)
    return { txHash, outputIndex, unresolved: true as const };
  const { utxo, from } = resolved;
  const scriptRef =
    utxo.scriptRef === undefined || utxo.scriptRef === null
      ? null
      : {
          language: utxo.scriptRef.type,
          // As the emulator holds it, and normalised to the double-wrapped
          // form the SDK application records use.
          script: utxo.scriptRef.script,
          hash: validatorToScriptHash(utxo.scriptRef),
        };
  return {
    txHash,
    outputIndex,
    resolvedFrom: from,
    address: describeAddress(utxo.address),
    assets: Object.fromEntries(
      Object.entries(utxo.assets).map(([unit, quantity]) => [
        unit,
        quantity.toString(),
      ]),
    ),
    datumHash: utxo.datumHash ?? null,
    inlineDatum: utxo.datum ?? null,
    scriptRef,
    // The same output re-encoded as a Conway transaction_output, so the
    // reader needs one output decoder. Not the original bytes.
    outputCbor: utxoToCore(utxo).output().to_cbor_hex(),
  };
};

const REDEEMER_TAGS: Record<number, string> = {
  0: "spend",
  1: "mint",
  2: "cert",
  3: "reward",
  4: "voting",
  5: "proposing",
};

const compareHex = (a: string, b: string) => (a < b ? -1 : a > b ? 1 : 0);

const readRedeemers = (witnesses: CML.TransactionWitnessSet) => {
  const redeemers = witnesses.redeemers();
  if (redeemers === undefined) return [];
  const flat = redeemers.to_flat_format();
  const out = [];
  for (let i = 0; i < flat.len(); i += 1) {
    const redeemer = flat.get(i);
    const units = redeemer.ex_units();
    out.push({
      tag: Number(redeemer.tag()),
      index: Number(redeemer.index()),
      dataCbor: redeemer.data().to_cbor_hex(),
      exUnits: { mem: units.mem().toString(), steps: units.steps().toString() },
    });
  }
  return out;
};

const witnessScripts = (witnesses: CML.TransactionWitnessSet) => {
  const scripts = new Map<string, { language: string; script: string }>();
  const collect = (
    language: string,
    list:
      | { len(): number; get(i: number): { to_cbor_hex(): string } }
      | undefined,
  ) => {
    for (let i = 0; i < (list?.len() ?? 0); i += 1) {
      const single = list!.get(i).to_cbor_hex();
      const script = applyDoubleCborEncoding(single);
      scripts.set(
        validatorToScriptHash({
          type: language as "PlutusV3",
          script,
        }),
        { language, script },
      );
    }
  };
  collect("PlutusV1", witnesses.plutus_v1_scripts());
  collect("PlutusV2", witnesses.plutus_v2_scripts());
  collect("PlutusV3", witnesses.plutus_v3_scripts());
  return scripts;
};

let sequence = 0;

const capture = async (emulator: EmulatorInternals, cbor: string) => {
  const transaction = CML.Transaction.from_cbor_hex(cbor);
  const body = transaction.body();
  const witnesses = transaction.witness_set();
  const redeemers = readRedeemers(witnesses);
  if (redeemers.length === 0) return undefined;

  const outRefs = (list: CML.TransactionInputList | undefined) => {
    const refs = [];
    for (let i = 0; i < (list?.len() ?? 0); i += 1) {
      const input = list!.get(i);
      refs.push({
        txHash: input.transaction_id().to_hex(),
        outputIndex: Number(input.index()),
      });
    }
    return refs;
  };
  const resolveAll = async (
    refs: readonly { txHash: string; outputIndex: number }[],
  ) =>
    Promise.all(
      refs.map(async ({ txHash, outputIndex }) =>
        describeUtxo(
          await resolveOutRef(emulator, txHash, outputIndex),
          txHash,
          outputIndex,
        ),
      ),
    );
  // In the order the body serialises them; `ledgerOrder` below is the order
  // redeemer pointers and the script context use.
  const inputs = await resolveAll(outRefs(body.inputs()));
  const referenceInputs = await resolveAll(outRefs(body.reference_inputs()));
  const collateralInputs = await resolveAll(outRefs(body.collateral_inputs()));

  const ledgerOrder = [...inputs].sort(
    (a, b) => compareHex(a.txHash, b.txHash) || a.outputIndex - b.outputIndex,
  );

  const mintPolicies: string[] = [];
  const mint = body.mint();
  if (mint !== undefined) {
    const keys = mint.keys();
    for (let i = 0; i < keys.len(); i += 1)
      mintPolicies.push(keys.get(i).to_hex());
  }
  const mintOrder = [...mintPolicies].sort(compareHex);

  const withdrawals: {
    rewardAddressHex: string;
    credential: { type: string; hash: string } | null;
    lovelace: string;
  }[] = [];
  const withdrawalMap = body.withdrawals();
  if (withdrawalMap !== undefined) {
    const keys = withdrawalMap.keys();
    for (let i = 0; i < keys.len(); i += 1) {
      const key = keys.get(i);
      const credential = key.payment();
      withdrawals.push({
        rewardAddressHex: key.to_address().to_hex(),
        credential:
          credential.kind() === CML.CredentialKind.Script
            ? { type: "Script", hash: credential.as_script()!.to_hex() }
            : { type: "Key", hash: credential.as_pub_key()!.to_hex() },
        lovelace: (withdrawalMap.get(key) ?? 0n).toString(),
      });
    }
  }
  // Ledger order of reward accounts: network, then credential with script
  // hashes before key hashes, then hash bytes.
  const withdrawalOrder = [...withdrawals].sort(
    (a, b) =>
      compareHex(a.rewardAddressHex.slice(1, 2), b.rewardAddressHex.slice(1, 2)) ||
      (a.credential?.type === b.credential?.type
        ? 0
        : a.credential?.type === "Script"
          ? -1
          : 1) ||
      compareHex(a.credential?.hash ?? "", b.credential?.hash ?? ""),
  );

  const inWitness = witnessScripts(witnesses);
  const referenceScripts = new Map<
    string,
    { language: string; script: string; outRef: string; role: string }
  >();
  for (const [role, list] of [
    ["referenceInput", referenceInputs],
    ["input", inputs],
  ] as const)
    for (const utxo of list)
      if (!("unresolved" in utxo) && utxo.scriptRef !== null)
        referenceScripts.set(utxo.scriptRef.hash, {
          language: utxo.scriptRef.language,
          script: utxo.scriptRef.script,
          outRef: `${utxo.txHash}#${utxo.outputIndex.toString()}`,
          role,
        });

  const described = redeemers.map((redeemer) => {
    const purpose = REDEEMER_TAGS[redeemer.tag] ?? `tag-${redeemer.tag.toString()}`;
    let scriptHash: string | null = null;
    let subject: unknown = null;
    if (purpose === "spend") {
      const input = ledgerOrder[redeemer.index];
      if (input !== undefined && !("unresolved" in input)) {
        subject = { outRef: `${input.txHash}#${input.outputIndex.toString()}` };
        scriptHash =
          input.address.payment?.type === "Script"
            ? input.address.payment.hash
            : null;
      }
    } else if (purpose === "mint") {
      scriptHash = mintOrder[redeemer.index] ?? null;
      subject = { policyId: scriptHash };
    } else if (purpose === "reward") {
      const withdrawal = withdrawalOrder[redeemer.index];
      subject = withdrawal ?? null;
      scriptHash =
        withdrawal?.credential?.type === "Script"
          ? withdrawal.credential.hash
          : null;
    }
    const witness = scriptHash === null ? undefined : inWitness.get(scriptHash);
    const reference =
      scriptHash === null ? undefined : referenceScripts.get(scriptHash);
    const scriptCbor = witness?.script ?? reference?.script ?? null;
    return {
      purpose,
      index: redeemer.index,
      dataCbor: redeemer.dataCbor,
      exUnits: redeemer.exUnits,
      subject,
      scriptHash,
      scriptLanguage: witness?.language ?? reference?.language ?? null,
      scriptSource:
        witness !== undefined
          ? { kind: "witness" }
          : reference !== undefined
            ? {
                kind: "referenceScript",
                outRef: reference.outRef,
                role: reference.role,
              }
            : { kind: "notFound" },
      applications:
        scriptHash === null ? [] : applicationsFor(scriptHash, scriptCbor),
    };
  });

  const state = expect.getState();
  const parameters = emulator.protocolParameters as unknown as Record<
    string,
    unknown
  > & { costModels?: Record<string, unknown> };
  const validityStart = body.validity_interval_start();
  const ttl = body.ttl();
  return {
    schema: "midgard-emulator-capture/v0",
    test: {
      file:
        repoRoot === undefined || state.testPath === undefined
          ? (state.testPath ?? null)
          : state.testPath.replace(`${repoRoot}/`, ""),
      name: state.currentTestName ?? null,
      sequenceInFile: sequence,
    },
    txHash: CML.hash_transaction(body).to_hex(),
    txCbor: cbor,
    emulator: {
      slot: emulator.slot,
      timeMs: emulator.time,
      blockHeight: emulator.blockHeight,
      slotLengthMs: 1000,
      // POSIX ms of slot 0, assuming nothing moved `time` and `slot` apart.
      zeroTimeMs: emulator.time - emulator.slot * 1000,
      zeroSlot: 0,
    },
    validity: {
      invalidBeforeSlot: validityStart === undefined ? null : Number(validityStart),
      invalidHereafterSlot: ttl === undefined ? null : Number(ttl),
    },
    protocol: {
      protocolMajorVersion: parameters.protocolMajorVersion ?? null,
      maxTxExMem: String(parameters.maxTxExMem),
      maxTxExSteps: String(parameters.maxTxExSteps),
      maxTxSize: parameters.maxTxSize ?? null,
      plutusV3CostModel: Object.values(
        (parameters.costModels?.PlutusV3 ?? []) as Record<string, number>,
      ),
    },
    inputs,
    referenceInputs,
    collateralInputs,
    redeemers: described,
  };
};

if (outDir !== undefined) {
  const next = Emulator.prototype.submitTx;
  Object.defineProperty(Emulator.prototype, "submitTx", {
    configurable: true,
    enumerable: false,
    writable: true,
    value: async function (this: Emulator, cbor: string) {
      let record: Awaited<ReturnType<typeof capture>>;
      let captureError: string | null = null;
      try {
        // Before the emulator applies it: afterwards the inputs are spent.
        record = await capture(this as EmulatorInternals, cbor);
      } catch (error) {
        captureError = error instanceof Error ? (error.stack ?? error.message) : String(error);
      }
      let accepted = true;
      let refusal: string | null = null;
      try {
        return await next.call(this, cbor);
      } catch (error) {
        accepted = false;
        refusal = error instanceof Error ? error.message : String(error);
        throw error;
      } finally {
        if (record !== undefined || captureError !== null) {
          const state = expect.getState();
          const directory = join(
            outDir,
            basename(state.testPath ?? "unknown-file").replace(/\.test\.tsx?$/u, ""),
          );
          mkdirSync(directory, { recursive: true });
          const name = `${sequence.toString().padStart(4, "0")}-${
            record?.txHash.slice(0, 12) ?? "capture-error"
          }.json`;
          sequence += 1;
          writeFileSync(
            join(directory, name),
            `${JSON.stringify(
              { ...(record ?? {}), emulatorAccepted: accepted, emulatorRefusal: refusal, captureError },
              null,
              1,
            )}\n`,
          );
        }
      }
    },
  });
}
