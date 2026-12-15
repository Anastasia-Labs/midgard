import { Store, Trie } from "@aiken-lang/merkle-patricia-forestry";
import {
  computeMidgardNativeTxId,
  EMPTY_CBOR_LIST,
  EMPTY_NULL_ROOT,
  encodeCbor,
  encodeMidgardNativeTxCompact,
  materializeMidgardNativeTxFromCanonical,
  MIDGARD_NATIVE_TX_VERSION,
  MIDGARD_POSIX_TIME_NONE,
  type MidgardNativeTxFull,
} from "@al-ft/midgard-core";
import { type L1SlotConfig } from "@al-ft/midgard-core/l1-slot-config";
import { type LucidDataSchema } from "@al-ft/midgard-core/lucid-data";
import { h32 } from "@al-ft/midgard-test-support/hex";
import { CML, Constr, Data, type LucidEvolution } from "@lucid-evolution/lucid";

import {
  buildCelestiaDaVerifierValidator,
  buildFeeAccountsValidator,
  EMPTY_MERKLE_TREE_ROOT,
  l1SlotConfigParameterData,
  parseFaultProofBlueprint,
  RESERVE_SCRIPT_TITLES,
} from "../src/index.js";
import {
  alwaysAuthenticated,
  alwaysScript,
  applyAllBlueprintParamsToScript,
  type Blueprint,
  makeAuthenticatedValidator,
  makeMintingValidator,
  makeSpendingValidator,
  type StateQueueTestContracts,
} from "./state-queue.state-queue-operator-funding-inputs.js";

/** The emulator Lucid's slot mapping, which the commit yield must be built with. */
export const emulatorL1SlotConfig = (lucid: LucidEvolution): L1SlotConfig => {
  const slotConfig = lucid.config().slotConfig;
  if (slotConfig === undefined)
    throw new Error("The emulator Lucid instance has no slot configuration");
  return slotConfig;
};

/**
 * The header `block_slot` the commit rule requires of a block committed at
 * `blockTime`: the L1 slot whose last millisecond is `blockTime`.
 */
export const commitBlockSlot = (
  lucid: LucidEvolution,
  blockTime: bigint,
): bigint => BigInt(lucid.unixTimeToSlot(Number(blockTime)));

export const buildTestContracts = async (
  realBlueprint: Blueprint,
  alwaysBlueprint: Blueprint,
  l1SlotConfig: L1SlotConfig,
  authority: string | StateQueueTestContracts["daVerifier"],
): Promise<StateQueueTestContracts> => {
  const hubOracleScript = alwaysScript(alwaysBlueprint, "hub_oracle", "mint");
  const parsedRealBlueprint = parseFaultProofBlueprint(realBlueprint);
  const daVerifier =
    typeof authority === "string"
      ? buildCelestiaDaVerifierValidator(parsedRealBlueprint, authority)
      : authority;
  const base = {
    hubOracle: makeAuthenticatedValidator(hubOracleScript, hubOracleScript),
    daVerifier,
    scheduler: alwaysAuthenticated(alwaysBlueprint, "scheduler"),
    activeOperators: alwaysAuthenticated(alwaysBlueprint, "active_operators"),
    retiredOperators: alwaysAuthenticated(alwaysBlueprint, "retired_operators"),
    fraudProof: alwaysAuthenticated(alwaysBlueprint, "fraud_proof"),
  };
  const computationThread = alwaysAuthenticated(alwaysBlueprint, "deposit");
  const availabilityChallenge = alwaysAuthenticated(
    alwaysBlueprint,
    "escape_hatch",
  );
  const someAvailabilityPolicy = new Constr(0, [
    availabilityChallenge.policyId,
  ]);
  const correctionLock = makeSpendingValidator(
    applyAllBlueprintParamsToScript(
      realBlueprint,
      "correction_lock.spend.spend",
      [base.hubOracle.policyId, someAvailabilityPolicy],
    ),
  );
  const stateQueueMintingScriptCBOR = applyAllBlueprintParamsToScript(
    realBlueprint,
    "state_queue.mint.mint",
    [
      base.hubOracle.policyId,
      correctionLock.spendingScriptHash,
      base.scheduler.policyId,
    ],
  );
  const stateQueueMinting = makeMintingValidator(stateQueueMintingScriptCBOR);
  const stateQueueSpendingScriptCBOR = applyAllBlueprintParamsToScript(
    realBlueprint,
    "state_queue.spend.spend",
    [
      stateQueueMinting.policyId,
      someAvailabilityPolicy,
      base.fraudProof.policyId,
    ],
  );
  const commitYield = makeSpendingValidator(
    applyAllBlueprintParamsToScript(
      realBlueprint,
      "state_queue_yields.commit.withdraw",
      [
        stateQueueMinting.policyId,
        base.hubOracle.policyId,
        correctionLock.spendingScriptHash,
        base.activeOperators.policyId,
        base.scheduler.policyId,
        base.daVerifier.withdrawalScriptHash,
        l1SlotConfigParameterData(l1SlotConfig),
      ],
    ),
  );
  const reserveWithdrawCBOR = applyAllBlueprintParamsToScript(
    realBlueprint,
    RESERVE_SCRIPT_TITLES.withdraw,
    [base.hubOracle.policyId, base.fraudProof.policyId],
  );
  const reserveWithdrawScript = makeSpendingValidator(reserveWithdrawCBOR);
  const reserveSpendCBOR = applyAllBlueprintParamsToScript(
    realBlueprint,
    RESERVE_SCRIPT_TITLES.spend,
    [reserveWithdrawScript.spendingScriptHash],
  );
  const reserve = {
    ...makeSpendingValidator(reserveSpendCBOR),
    withdrawalScriptCBOR: reserveWithdrawCBOR,
    withdrawalScript: reserveWithdrawScript.spendingScript,
    withdrawalScriptHash: reserveWithdrawScript.spendingScriptHash,
  };
  const feeAccounts = buildFeeAccountsValidator(
    parsedRealBlueprint,
    "Preprod",
    {
      hubOracle: base.hubOracle,
      stateQueue: stateQueueMinting,
      reserve,
    },
  );
  const mergeYield = makeSpendingValidator(
    applyAllBlueprintParamsToScript(
      realBlueprint,
      "state_queue_yields.merge.withdraw",
      [
        stateQueueMinting.policyId,
        base.hubOracle.policyId,
        correctionLock.spendingScriptHash,
        feeAccounts.policyId,
      ],
    ),
  );
  const fraudRemovalYield = makeSpendingValidator(
    applyAllBlueprintParamsToScript(
      realBlueprint,
      "state_queue_yields.remove_fraudulent.withdraw",
      [
        stateQueueMinting.policyId,
        base.hubOracle.policyId,
        correctionLock.spendingScriptHash,
        base.activeOperators.policyId,
        base.retiredOperators.policyId,
        base.fraudProof.policyId,
        someAvailabilityPolicy,
      ],
    ),
  );

  return {
    ...base,
    correctionLock,
    commitYield,
    mergeYield,
    fraudRemovalYield,
    availabilityChallenge,
    computationThread,
    reserve,
    feeAccounts,
    stateQueue: {
      ...stateQueueMinting,
      ...makeSpendingValidator(stateQueueSpendingScriptCBOR),
    },
  };
};

export const roundTrip = <A>(value: A, schema: LucidDataSchema): A =>
  Data.from(Data.to(value, schema), schema) as A;

const trieRootHex = (trie: Trie): string =>
  trie.hash === null || trie.hash === undefined
    ? EMPTY_MERKLE_TREE_ROOT
    : Buffer.from(trie.hash).toString("hex");

const outputReferenceCbor = (txHash: string, outputIndex: bigint): Buffer =>
  Buffer.from(
    CML.TransactionInput.new(
      CML.TransactionHash.from_hex(txHash),
      outputIndex,
    ).to_cbor_bytes(),
  );

const makeNativeTx = (
  spendInputCbors: readonly Buffer[],
  fee: bigint,
): MidgardNativeTxFull =>
  materializeMidgardNativeTxFromCanonical({
    version: MIDGARD_NATIVE_TX_VERSION,
    validity: "TxIsValid",
    body: {
      spendInputsPreimageCbor: encodeCbor(spendInputCbors),
      referenceInputsPreimageCbor: EMPTY_CBOR_LIST,
      outputsPreimageCbor: EMPTY_CBOR_LIST,
      requiredObserversPreimageCbor: EMPTY_CBOR_LIST,
      requiredSignersPreimageCbor: EMPTY_CBOR_LIST,
      mintPreimageCbor: EMPTY_CBOR_LIST,
      scriptIntegrityHash: EMPTY_NULL_ROOT,
      auxiliaryDataHash: EMPTY_NULL_ROOT,
      fee,
      validityIntervalStart: MIDGARD_POSIX_TIME_NONE,
      validityIntervalEnd: MIDGARD_POSIX_TIME_NONE,
      networkId: 0n,
    },
    witnessSet: {
      addrTxWitsPreimageCbor: EMPTY_CBOR_LIST,
      scriptTxWitsPreimageCbor: EMPTY_CBOR_LIST,
      redeemerTxWitsPreimageCbor: EMPTY_CBOR_LIST,
    },
  });

export const buildTransactionsRoot = async (): Promise<string> => {
  const tx1 = makeNativeTx(
    [outputReferenceCbor(h32(0x11), 0n), outputReferenceCbor(h32(0x22), 1n)],
    1n,
  );
  const tx2 = makeNativeTx(
    [outputReferenceCbor(h32(0x33), 0n), outputReferenceCbor(h32(0x44), 2n)],
    2n,
  );
  const store = new Store(undefined);
  await store.ready();
  const trie = new Trie(store);

  for (const nativeTx of [tx1, tx2]) {
    await trie.insert(
      computeMidgardNativeTxId(nativeTx),
      encodeMidgardNativeTxCompact(nativeTx.compact),
    );
  }

  return trieRootHex(trie);
};

export const TWO_TRANSACTION_HEADER_COMMITMENTS = {
  transitionTraceRoot: h32(0x55),
  eventToStepRoot: h32(0x66),
  validationTracesRoot: EMPTY_MERKLE_TREE_ROOT,
  l2TransactionCount: 2n,
  totalEventCount: 2n,
  transitionStepCount: 2n,
  validationTraceCount: 0n,
} as const;
