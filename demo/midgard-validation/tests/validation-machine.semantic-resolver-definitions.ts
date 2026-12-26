import { readFileSync } from "node:fs";
import { resolve } from "node:path";

import type { MidgardVersionedScript } from "@al-ft/midgard-core";
import { canonicalPlutusDataCbor } from "@al-ft/midgard-core/plutus-data-cbor";
import { Constr, Data } from "@lucid-evolution/lucid";
import { expect } from "vitest";

import {
  buildValidationOneStepArgument,
  cekKind,
  type DeterministicValidationMachineTrace,
  validationSemanticResolverIndex,
  valueAndMintKind,
} from "../src/index.js";
import { decodeRecordResolverOf } from "./helpers/cek-decode-record-resolver.js";

export const root = (byte: number): string =>
  Buffer.alloc(32, byte).toString("hex");

const validationBlueprintPath =
  process.env.MIDGARD_REAL_BLUEPRINT_PATH ??
  resolve(process.cwd(), "../../onchain/plutarch/plutus.json");

export const validationDisputeBlueprint = JSON.parse(
  readFileSync(validationBlueprintPath, "utf8"),
) as unknown;

// The auxiliary witness holds no ABI position in a regenerated blueprint:
// every consumer reads it as `Data` through the yield dispatchers'
// builtin decodes, so Aiken emits no definition for
// `midgard/validation_machine/machine_types/ValidationAuxiliaryWitnessV1`.
// The wire pin therefore lives in the generated 37-arm tag/arity corpus
// (`validation-controls-abi.test.ts` freezes its bytes and blake2b digest)
// plus the cross-language producer vectors in
// `onchain/aiken/lib/midgard/validation-one-step-cross-language.test.ak`;
// this helper is the envelope half of that pin — canonical Plutus Data,
// a frozen constructor tag, the frozen arity, and the argument size cap.
const auxiliaryArityByTag = new Map(
  (
    JSON.parse(
      readFileSync(
        new URL(
          "./fixtures/validation-auxiliary-witness-v1.generated.json",
          import.meta.url,
        ),
        "utf8",
      ),
    ) as {
      readonly constructors: readonly {
        readonly tag: number;
        readonly arity: number;
      }[];
    }
  ).constructors.map((entry) => [entry.tag, entry.arity] as const),
);

export const assertPinnedAuxiliaryEnvelope = (cbor: Buffer): void => {
  if (cbor.length > 16 * 1024 - 1) {
    throw new Error("auxiliary witness exceeds the argument envelope");
  }
  const hex = cbor.toString("hex");
  canonicalPlutusDataCbor(hex);
  const decoded = Data.from(hex);
  if (!(decoded instanceof Constr)) {
    throw new Error("auxiliary witness must be a constructor");
  }
  const arity = auxiliaryArityByTag.get(decoded.index);
  if (arity === undefined) {
    throw new Error(
      `auxiliary witness tag ${decoded.index.toString()} is not a frozen V1 arm`,
    );
  }
  if (decoded.fields.length !== arity) {
    throw new Error(
      `auxiliary witness tag ${decoded.index.toString()} carries ${decoded.fields.length.toString()} fields, frozen arity is ${arity.toString()}`,
    );
  }
};

// The cek and ValueAndMint indices decompose into semantic kinds
// in `cek_v1` / `value_and_mint_v1` prepare order. The index function is total
// over every witness a deterministic trace emits; these tables pin the
// kind → semantic-resolver-index map the builders and the totality verifier
// both read.
const cekSemanticIndexByKind = {
  finish: 0,
  selection: 1,
  context: 2,
  core: 3,
} as const;

export const valueAndMintSemanticIndexByKind = {
  begin: 0,
  replayBegin: 1,
  replayInput: 2,
  replayAsset: 3,
  replayFinish: 4,
  outputDescriptor: 5,
  outputAsset: 6,
  outputFinish: 7,
  mintAsset: 8,
  mintFinish: 9,
  finalize: 10,
} as const;

/** `scripts` are the transaction's carried scripts, for CEK selections. */
export const expectCekAndValueAndMintTotality = (
  trace: DeterministicValidationMachineTrace,
  scripts: readonly MidgardVersionedScript[] = [],
) => {
  const cekWitnesses = trace.witnesses.filter(
    (witness) => witness.phase === "cek",
  );
  const cekKinds = cekWitnesses.map(cekKind);
  expect(cekWitnesses.map(validationSemanticResolverIndex)).toEqual(
    cekKinds.map((kind) => cekSemanticIndexByKind[kind]),
  );
  for (const [index, witness] of cekWitnesses.entries()) {
    const kind = cekKinds[index];
    const auxiliaryKind = witness.auxiliary?.kind ?? null;
    if (kind === "finish") {
      // The stand-alone hand-off exists only when there is nothing to
      // select (`cek_control_is_finish_v1`): a Plutus trace hands off from
      // its last core step, a native selection from its last selection.
      expect(auxiliaryKind).toBeNull();
      expect(cekWitnesses).toHaveLength(1);
    } else if (kind === "selection") {
      expect(auxiliaryKind).toBe("nativeExecutionScan");
    } else if (kind === "core") {
      expect(auxiliaryKind).toBe("cekCoreStep");
    } else {
      expect(auxiliaryKind).not.toBe("cekCoreStep");
      expect(auxiliaryKind).not.toBe("nativeExecutionScan");
    }
  }
  const valueAndMintWitnesses = trace.witnesses.filter(
    (witness) => witness.phase === "valueAndMint",
  );
  const valueAndMintKinds = valueAndMintWitnesses.map(valueAndMintKind);
  expect(valueAndMintWitnesses.map(validationSemanticResolverIndex)).toEqual(
    valueAndMintKinds.map((kind) => valueAndMintSemanticIndexByKind[kind]),
  );
  expect(valueAndMintKinds[0]).toBe("begin");
  expect(valueAndMintKinds[1]).toBe("replayBegin");
  expect(valueAndMintKinds.at(-1)).toBe("finalize");
  expect(valueAndMintKinds.at(-2)).toBe("mintFinish");
  for (const [index, witness] of valueAndMintWitnesses.entries()) {
    const kind = valueAndMintKinds[index];
    const auxiliaryKind = witness.auxiliary?.kind ?? null;
    const expectedAuxiliaryKind = {
      begin: null,
      replayBegin: null,
      replayInput: "resolvedInputReplay",
      replayAsset: "valueInputAsset",
      replayFinish: null,
      outputDescriptor: "valueOutputDescriptor",
      outputAsset: "valueOutputAsset",
      outputFinish: null,
      mintAsset: "valueMintAsset",
      mintFinish: null,
      finalize: null,
    }[kind];
    expect(auxiliaryKind).toBe(expectedAuxiliaryKind);
  }
  // Every witness in the trace names a semantic resolver inside its index's
  // count (the totality property the verifier reads live).
  const counts = [2, 1, 1, 2, 4, 14, 2, 6, 29, 3, 4, 4, 11] as const;
  for (const oneStep of trace.states.slice(0, -1).map((_state, stateIndex) =>
    buildValidationOneStepArgument({
      trace,
      stateIndex,
      resolveCekDecodeRecord: decodeRecordResolverOf(scripts),
    }),
  )) {
    expect(oneStep.semanticResolverIndex).toBeGreaterThanOrEqual(0);
    expect(oneStep.semanticResolverIndex).toBeLessThan(
      counts[oneStep.resolverIndex]!,
    );
  }
  return { cekKinds, valueAndMintKinds };
};
