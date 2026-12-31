/**
 * A validation case deployment on the emulator: the case validator (mint and
 * spend under one hash, the thread policy K), its configuration, the thread
 * expiry, the award and the bond, with the thread holders over K. Every
 * Plutus script is read from a published reference script.
 *
 * The surroundings are native stand-ins the wallet signs for: the
 * computation-thread policy, the hub oracle policy, the active-operators
 * policy and node holder, the fraud-proof policy and address, and the
 * source address the case configuration names. The source stand-in is the
 * VerifySource seam: it opens a case with any datum the test gives it,
 * where source-v1 would derive that datum from the challenged block.
 */
import {
  MIDGARD_VALIDATION_DISPUTE_SIDE_CLOCK_MS,
  MIDGARD_VALIDATION_DISPUTE_THREAD_FEE_RESERVE_LOVELACE,
} from "@al-ft/midgard-core";
import { SELECTED_DEPLOYMENT_PROFILE } from "@al-ft/midgard-core/deployment-profile";
import {
  HUB_ORACLE_ASSET_NAME,
  HubOracleDatum,
  parseFaultProofBlueprint,
} from "@al-ft/midgard-sdk/core";
import {
  appendValidationCaseConfigInitialization,
  protocolTreasuryAddress,
  VALIDATION_CASE_CONFIG_ASSET_NAME,
  validationCaseConfigAddress,
} from "@al-ft/midgard-sdk/da";
import {
  appendProtocolParamsInitialization,
  buildProtocolParamsValidators,
} from "@al-ft/midgard-sdk/deployment";
import { buildValidationCaseContracts } from "@al-ft/midgard-sdk/fraud-proof";
import {
  Data,
  type Native,
  paymentCredentialOf,
  type Script,
  scriptFromNative,
  type TxBuilder,
  type TxSignBuilder,
  type UTxO,
  validatorToAddress,
  validatorToRewardAddress,
  validatorToScriptHash,
} from "@lucid-evolution/lucid";

import {
  network,
  readBlueprint,
  realBlueprintPath,
} from "./emulator/blueprints.js";
import { publishPlainReferenceScriptUtxo } from "./emulator/reference-scripts.publish-operator-lifecycle-reference-scripts.js";
import {
  cap,
  createdAt,
  deploy,
  type DeployedScript,
  deployThreadHolders,
  fraudProofOutputLovelace,
  type GameScene,
  newEmulator,
  newKey,
  scriptAddress,
  TRACE_TITLES,
} from "./validation-game-scene.js";

/** The bond every case of this deployment locks. */
export const bondLovelace = 1_000_000_000n;
/** What a VerifySource leaves in the case: the fraud-proof output and a fee. */
export const caseFloorLovelace = fraudProofOutputLovelace + cap;
/** What a Defend leaves in the thread: the receipt output and the reserve. */
export const threadFloorLovelace =
  fraudProofOutputLovelace +
  MIDGARD_VALIDATION_DISPUTE_THREAD_FEE_RESERVE_LOVELACE;
export const sideClockMs = MIDGARD_VALIDATION_DISPUTE_SIDE_CLOCK_MS;

const timing = SELECTED_DEPLOYMENT_PROFILE.timing;

/** The last Defend lower bound: `started_at + C + L_d` (`defense_deadline`). */
export const defenseDeadline = (startedAt: number) =>
  startedAt + sideClockMs + timing.dispute_max_validity_range_ms;

export const treasuryAddress = () =>
  protocolTreasuryAddress(
    network,
    SELECTED_DEPLOYMENT_PROFILE.protocol_treasury_native_script,
  );

/** A native script only the wallet satisfies, distinct for each `depth`. */
const walletScript = (walletKey: string, depth: number): DeployedScript => {
  let native: Native = { type: "sig", keyHash: walletKey };
  for (let level = 0; level < depth; level += 1) {
    native = { type: "all", scripts: [native] };
  }
  const script = scriptFromNative(native);
  return {
    script,
    hash: validatorToScriptHash(script),
    address: validatorToAddress(network, script),
  };
};

export type CaseWorld = GameScene &
  ReturnType<typeof buildProtocolParamsValidators> & {
    /** The case validator: its hash is K, the case and thread policy. */
    readonly caseValidator: DeployedScript;
    readonly award: DeployedScript;
    readonly bond: DeployedScript;
    /** The thread expiry: its script, hash and registered reward address. */
    readonly threadExpiry: {
      readonly script: Script;
      readonly hash: string;
      readonly reward: string;
    };
    /** The reference inputs holding the configuration and the hub NFTs. */
    readonly config: UTxO;
    readonly hub: UTxO;
    readonly computationThreadPolicy: DeployedScript;
    readonly activeOperatorsPolicy: DeployedScript;
    readonly nodeHolder: DeployedScript;
    readonly source: DeployedScript;
    readonly fraudProofPolicy: DeployedScript;
    readonly fraudProofAddress: string;
  };

/** Signs with the wallet and any extra keys, and submits. */
export const submitSigned = async (
  world: Pick<GameScene, "lucid">,
  built: TxSignBuilder,
  signingKeys: readonly string[] = [],
): Promise<{ readonly hash: string }> => {
  let signing = built.sign.withWallet();
  for (const key of signingKeys) signing = signing.sign.withPrivateKey(key);
  const signed = await signing.complete();
  const hash = await signed.submit();
  await world.lucid.awaitTx(hash);
  return { hash };
};

const submitBuilder = async (world: Pick<GameScene, "lucid">, tx: TxBuilder) =>
  (await submitSigned(world, await tx.complete({ localUPLCEval: true }))).hash;

const addressData = (scriptHash: string) => ({
  paymentCredential: { ScriptCredential: [scriptHash] as [string] },
  stakeCredential: null,
});

/**
 * The hub oracle datum encoded through the canonical `HubOracleDatum` schema.
 * The case reads three fields: `active_operators`, `fraud_proof`, and
 * `fraud_proof_addr`.
 */
const hubDatum = (
  activeOperatorsPolicyId: string,
  fraudProofPolicyId: string,
  fraudProofAddressHash: string,
) => {
  const zeroHash = "00".repeat(28);
  const zeroAddr = addressData(zeroHash);
  return Data.to(
    {
      registered_operators: zeroHash,
      active_operators: activeOperatorsPolicyId,
      retired_operators: zeroHash,
      scheduler: zeroHash,
      state_queue: zeroHash,
      fraud_proof_catalogue: zeroHash,
      fraud_proof: fraudProofPolicyId,
      deposit: zeroHash,
      withdrawal: zeroHash,
      tx_order: zeroHash,
      registered_operators_addr: zeroAddr,
      active_operators_addr: zeroAddr,
      retired_operators_addr: zeroAddr,
      scheduler_addr: zeroAddr,
      state_queue_addr: zeroAddr,
      fraud_proof_catalogue_addr: zeroAddr,
      fraud_proof_addr: addressData(fraudProofAddressHash),
      deposit_addr: zeroAddr,
      withdrawal_addr: zeroAddr,
      tx_order_addr: zeroAddr,
      reserve_addr: zeroAddr,
      reserve_observer: zeroHash,
      fee_accounts: zeroHash,
      fee_accounts_addr: zeroAddr,
    },
    HubOracleDatum,
  );
};

export const setUpCaseWorld = async (): Promise<CaseWorld> => {
  const { wallet, emulator, lucid } = await newEmulator();
  const prover = newKey();
  const walletKey = paymentCredentialOf(wallet.address).hash;
  const computationThreadPolicy = walletScript(walletKey, 1);
  const hubPolicy = walletScript(walletKey, 2);
  const activeOperatorsPolicy = walletScript(walletKey, 3);
  const nodeHolder = walletScript(walletKey, 4);
  const source = walletScript(walletKey, 5);
  const fraudProofPolicy = walletScript(walletKey, 6);
  const fraudProofHolder = walletScript(walletKey, 7);
  const nonceHolder = walletScript(walletKey, 8);
  const park = scriptAddress("2f".repeat(28));

  const nonce = await createdAt(
    { lucid },
    await submitBuilder(
      { lucid },
      lucid
        .newTx()
        .pay.ToAddress(nonceHolder.address, { lovelace: 5_000_000n }),
    ),
    0,
  );
  const blueprint = parseFaultProofBlueprint(readBlueprint(realBlueprintPath));
  const protocol = buildProtocolParamsValidators(blueprint, network, nonce);
  const contracts = buildValidationCaseContracts({
    blueprint,
    protocolParamsPolicyId: protocol.protocolParams.policyId,
    network,
    hubOraclePolicyId: hubPolicy.hash,
    computationThreadPolicyId: computationThreadPolicy.hash,
    disputeBondLovelace: bondLovelace,
    caseConfigInitializationNonce: nonce,
  });
  const threadPolicyId = contracts.case.policyId;
  const threadExpiry = {
    script: contracts.threadExpiry.withdrawalScript,
    hash: contracts.threadExpiry.withdrawalScriptHash,
    reward: validatorToRewardAddress(
      network,
      contracts.threadExpiry.withdrawalScript,
    ),
  };
  const award: DeployedScript = {
    script: contracts.award.spendingScript,
    hash: contracts.award.spendingScriptHash,
    address: contracts.award.spendingScriptAddress,
  };
  const caseValidator: DeployedScript = {
    script: contracts.case.spendingScript,
    hash: contracts.case.spendingScriptHash,
    address: contracts.case.spendingScriptAddress,
  };
  const holders = deployThreadHolders(
    threadPolicyId,
    threadExpiry.hash,
    award.hash,
  );
  const bond = deploy(TRACE_TITLES.bond, [threadPolicyId]);

  const scriptReferences = new Map<string, UTxO>();
  const published = [
    ["case_config_v1", contracts.caseConfig.mintingScript],
    ["case_v1", caseValidator.script],
    ["award_v1", award.script],
    ["game_v1", holders.game.script],
    ["boundary_v1", holders.boundary.script],
    ["timeout_v1", holders.timeout.script],
    ["dispute_bond_v1", bond.script],
    ["thread_expiry_v1", threadExpiry.script],
  ] as const;
  for (const [label, script] of published) {
    const { utxo } = await publishPlainReferenceScriptUtxo({
      lucid,
      script,
      label,
    });
    scriptReferences.set(validatorToScriptHash(script), utxo);
  }

  await submitBuilder(
    { lucid },
    lucid.newTx().register.Stake(threadExpiry.reward),
  );

  const hubUnit = hubPolicy.hash + HUB_ORACLE_ASSET_NAME;
  const hub = await createdAt(
    { lucid },
    await submitBuilder(
      { lucid },
      lucid
        .newTx()
        .mintAssets({ [hubUnit]: 1n })
        .attach.MintingPolicy(hubPolicy.script)
        .pay.ToContract(
          park,
          {
            kind: "inline",
            value: hubDatum(
              activeOperatorsPolicy.hash,
              fraudProofPolicy.hash,
              fraudProofHolder.hash,
            ),
          },
          { [hubUnit]: 1n },
        ),
    ),
    0,
  );

  const caseConfigReference = scriptReferences.get(
    contracts.caseConfig.policyId,
  );
  if (caseConfigReference === undefined) {
    throw new Error("unpublished case configuration minting script");
  }
  const configTx = appendValidationCaseConfigInitialization(
    lucid
      .newTx()
      .collectFrom([nonce])
      .attach.SpendingValidator(nonceHolder.script),
    {
      network,
      contracts: {
        caseConfig: contracts.caseConfig,
        source: { spendingScriptHash: source.hash },
        game: { spendingScriptHash: holders.game.hash },
        boundary: { spendingScriptHash: holders.boundary.hash },
        award: contracts.award,
        timeout: { spendingScriptHash: holders.timeout.hash },
        disputeBond: { spendingScriptHash: bond.hash },
        threadExpiry: contracts.threadExpiry,
      },
      referenceScript: caseConfigReference,
    },
  );
  await submitBuilder(
    { lucid },
    appendProtocolParamsInitialization(
      configTx.attach.MintingPolicy(protocol.protocolParams.mintingScript),
      protocol,
      {
        owners: [walletKey],
        threshold: 1n,
        minFeeA: 0n,
        minFeeB: 0n,
        l1SlotConfig: {
          zeroTime: emulator.now(),
          zeroSlot: emulator.slot,
          slotLength: 1000,
        },
      },
    ),
  );
  const [config] = await lucid.utxosAtWithUnit(
    validationCaseConfigAddress(network, contracts.caseConfig),
    contracts.caseConfig.policyId + VALIDATION_CASE_CONFIG_ASSET_NAME,
  );

  return {
    lucid,
    emulator,
    wallet,
    ...protocol,
    proverSigningKey: prover.signingKey,
    proverKey: prover.hash,
    proverAddress: prover.address,
    threadPolicyId,
    threadExpiryHash: threadExpiry.hash,
    ...holders,
    scriptReferences,
    caseValidator,
    award,
    bond,
    threadExpiry,
    config: config!,
    hub,
    computationThreadPolicy,
    activeOperatorsPolicy,
    nodeHolder,
    source,
    fraudProofPolicy,
    fraudProofAddress: fraudProofHolder.address,
  };
};

/** The script reference for `script`, which the world published. */
export const referenceOf = (
  world: CaseWorld,
  script: Pick<DeployedScript, "hash">,
) => {
  const reference = world.scriptReferences.get(script.hash);
  if (reference === undefined) throw new Error("unpublished script");
  return reference;
};
