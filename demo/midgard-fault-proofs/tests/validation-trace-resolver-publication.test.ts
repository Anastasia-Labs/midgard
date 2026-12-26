/** Publishes every validation-trace semantic resolver as a reference script
 * and holds each to the publication reserve; most resolvers have no
 * lifecycle fixture that would publish them. */
import {
  VALIDATION_TRACE_DISPUTE_FAULT_PROOF_TITLES,
  type ValidationTraceDisputeFaultProofContracts,
} from "@al-ft/midgard-sdk/fraud-proof";
import {
  Emulator,
  generateEmulatorAccount,
  Lucid,
  PROTOCOL_PARAMETERS_DEFAULT,
} from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import { VAN_ROSSEM_PUBLICATION_RESERVE_BYTES } from "../src/proof-fit/van-rossem.js";
import {
  alwaysSucceedsBlueprintPath,
  readBlueprint,
  realBlueprintPath,
} from "./support/emulator/blueprints.js";
import { buildMinimalFaultProofContracts } from "./support/emulator/contracts.build-minimal-fault-proof-contracts.js";
import { EMULATOR_PROTOCOL_PARAMETERS } from "./support/emulator/protocol-parameters.js";
import { publishPlainReferenceScriptUtxo } from "./support/emulator/reference-scripts.publish-operator-lifecycle-reference-scripts.js";

/** Entry names in `semanticResolvers` order: the `semantics` title table's
 * keys, then the shared stage-one redeemer envelope appended last. */
const SEMANTIC_RESOLVER_NAMES: readonly string[] = [
  ...Object.keys(VALIDATION_TRACE_DISPUTE_FAULT_PROOF_TITLES.semantics),
  "scriptSourcesStageOneRedeemerEnvelope",
];

describe("validation-trace resolver publication", () => {
  it("publishes every semantic resolver under the real L1 limit", async () => {
    const real = readBlueprint(realBlueprintPath);
    const publisher = generateEmulatorAccount({ lovelace: 400_000_000_000n });
    const emulator = new Emulator([publisher], {
      ...EMULATOR_PROTOCOL_PARAMETERS,
      maxTxSize: PROTOCOL_PARAMETERS_DEFAULT.maxTxSize,
    });
    const lucid = await Lucid(emulator, "Custom");
    lucid.selectWallet.fromSeed(publisher.seedPhrase);
    const nonce = (await lucid.wallet().getUtxos())[0]!;
    const contracts = await buildMinimalFaultProofContracts(
      real,
      readBlueprint(alwaysSucceedsBlueprintPath),
      nonce,
      { realValidationTraceDispute: true, alwaysFraudProofCatalogue: true },
    );
    const family = (
      contracts as typeof contracts & ValidationTraceDisputeFaultProofContracts
    ).validationTraceDispute;
    expect(family.semanticResolvers.length).toBe(
      SEMANTIC_RESOLVER_NAMES.length,
    );

    for (const [index, name] of SEMANTIC_RESOLVER_NAMES.entries()) {
      const contract = family.semanticResolvers[index];
      if (contract === undefined) {
        throw new Error(
          `semantic resolver ${index.toString()} is not deployed`,
        );
      }
      const result = await publishPlainReferenceScriptUtxo({
        lucid,
        script: contract.spendingScript,
        label: `validation semantic resolver ${name}`,
      });
      const measurement = result.publicationMeasurement;
      expect(measurement.l1ByteMargin, name).toBeGreaterThanOrEqual(
        VAN_ROSSEM_PUBLICATION_RESERVE_BYTES,
      );
    }
  }, 1_800_000);
});
