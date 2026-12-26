import {
  DA_RUNTIME_MANIFEST_SCHEMA_VERSION,
  DA_TRANSPORT_LIMITS,
  DA_TRANSPORT_PROTOCOL_VERSION,
} from "@al-ft/midgard-core/da-transport";
import {
  computeDeploymentManifestDaCommitteeSignersHash,
  computeDeploymentManifestJsonDigest,
  DEPLOYMENT_MANIFEST_ECONOMICS_BY_PROFILE,
  DEPLOYMENT_MANIFEST_REFERENCE_SCRIPT_CONTRACT_BY_ROLE,
  type DeploymentManifest,
  normalizeDeploymentManifestJsonValue,
  verifyFinalizedDeploymentManifest,
} from "@al-ft/midgard-core/deployment-manifest-identity";
import { NAMED_NETWORK_L1_SLOT_CONFIGS } from "@al-ft/midgard-core/l1-slot-config";
import { type MidgardValidators } from "@al-ft/midgard-sdk/core";
import {
  REFERENCE_SCRIPT_AUTH_TOKEN_NAMES,
  type ReferenceScriptAuthPolicyDeploymentInfo,
} from "@al-ft/midgard-sdk/state-queue";
import { h32ForOrdinal } from "@al-ft/midgard-test-support/hex";
import { validatorToScriptHash } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { buildContractDeploymentInfoFromContracts } from "../../src/commands/contract-deployment-info.build-contract-deployment-info-from-contracts.js";
import { buildDeploymentManifest } from "../../src/commands/contract-deployment-info.build-deployment-manifest.js";
import type { DeploymentManifestIdentityContext } from "../../src/commands/contract-deployment-info.build-reference-script-out-ref-map.js";
import {
  buildFraudProofCatalogueDeploymentInfo,
  fraudProofsToIndexedValidators,
} from "../../src/transactions/initialization.atomic-protocol-init-reference-scripts-from-publications.js";
import { TEST_AVAILABILITY_CHALLENGE } from "./availability-challenge.js";
import { TEST_CARDANO_PROTOCOL_PARAMETERS } from "./cardano-protocol-parameters.js";
import { loadRealMidgardContractsForTest } from "./real-midgard-contracts.js";

const DA_VKEY = "44".repeat(32);
const CARDANO_PARAMETERS = TEST_CARDANO_PROTOCOL_PARAMETERS;
const IDENTITY: DeploymentManifestIdentityContext = {
  l1SlotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
  availabilityChallenge: TEST_AVAILABILITY_CHALLENGE,
  economics: DEPLOYMENT_MANIFEST_ECONOMICS_BY_PROFILE["bounded-acceptance-v1"],
  cardanoProtocolParameters: {
    snapshot: CARDANO_PARAMETERS,
    digest: computeDeploymentManifestJsonDigest(CARDANO_PARAMETERS),
  },
  genesis: {
    headerHash: "00".repeat(28),
    utxoSetDigest: computeDeploymentManifestJsonDigest(
      normalizeDeploymentManifestJsonValue([]),
    ),
  },
  da: {
    scheme: "committee-v1" as const,
    committeeVkeys: [DA_VKEY],
    committeeSignersHash: computeDeploymentManifestDaCommitteeSignersHash([
      DA_VKEY,
    ]),
    threshold: 1,
    transportProfile: {
      protocolVersion: DA_TRANSPORT_PROTOCOL_VERSION,
      runtimeManifestSchemaVersion: DA_RUNTIME_MANIFEST_SCHEMA_VERSION,
      envelopeEncoding: "identity",
      zstdLevel: 3,
      limits: DA_TRANSPORT_LIMITS,
      retentionDays: DA_TRANSPORT_LIMITS.minimumRetentionDays,
    },
  },
  artifacts: { blueprintHash: "55".repeat(32) },
};

export const makeFinalizedDeploymentManifestFixture = async (
  options: {
    readonly contracts?: MidgardValidators;
    readonly authPolicy?: ReferenceScriptAuthPolicyDeploymentInfo;
    readonly outRefs?: ReadonlyMap<
      string,
      { readonly txHash: string; readonly outputIndex: number }
    >;
    readonly blueprintHash?: string;
    readonly nonce?: { readonly txHash: string; readonly outputIndex: number };
    readonly deployAddress?: string;
    readonly initProtocol?: DeploymentManifest["steps"]["initProtocol"];
  } = {},
): Promise<DeploymentManifest> => {
  const nonce = options.nonce ?? { txHash: "ab".repeat(32), outputIndex: 0 };
  const contracts =
    options.contracts ?? (await loadRealMidgardContractsForTest(nonce));
  const nativeScriptCbor = "820500";
  const referenceScriptAuthPolicy: ReferenceScriptAuthPolicyDeploymentInfo =
    options.authPolicy ?? {
      policyId: validatorToScriptHash({
        type: "Native",
        script: nativeScriptCbor,
      }),
      nativeScript: {
        type: "Native",
        cborHex: nativeScriptCbor,
        expiresAtSlot: 0,
        expiresAtUnixTime: 0,
        timelockDurationMs: 1,
      },
      tokenNames: REFERENCE_SCRIPT_AUTH_TOKEN_NAMES,
      postTimelockAudit: { required: true, rule: "test fixture" },
    };
  const referenceScriptOutRefs =
    options.outRefs ??
    new Map(
      Object.values(DEPLOYMENT_MANIFEST_REFERENCE_SCRIPT_CONTRACT_BY_ROLE).map(
        (contractName, index) => [
          contractName,
          {
            txHash: h32ForOrdinal(index + 1),
            outputIndex: 0,
          },
        ],
      ),
    );
  const catalogue = await Effect.runPromise(
    buildFraudProofCatalogueDeploymentInfo(
      fraudProofsToIndexedValidators(contracts.fraudProofs),
    ),
  );
  return verifyFinalizedDeploymentManifest(
    buildDeploymentManifest(
      buildContractDeploymentInfoFromContracts(
        contracts,
        referenceScriptAuthPolicy,
        referenceScriptOutRefs,
        catalogue,
      ),
      {
        network: "Preprod",
        ...IDENTITY,
        artifacts: {
          blueprintHash:
            options.blueprintHash ?? IDENTITY.artifacts.blueprintHash,
        },
        referenceScriptDeployAddress:
          options.deployAddress ?? "addr_test1reference",
        hubOracleOneShotTxHash: nonce.txHash,
        hubOracleOneShotOutputIndex: nonce.outputIndex,
        hubOracleOneShotStatus: "consumed_by_init",
        steps: {
          initProtocol: options.initProtocol ?? { status: "complete" },
          availabilityRegistration: { status: "complete" },
        },
      },
    ),
  );
};
