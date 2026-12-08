import {
  addressDataFromBech32,
  HubOracleDatum,
  scriptRewardAddress,
} from "@al-ft/midgard-sdk/core";
import {
  appendEventHistoryInitialization,
  buildReserveValidator,
} from "@al-ft/midgard-sdk/deployment";
import {
  loadUserHistoryBlueprint,
  USER_HISTORY_PROTOCOL_PARAMETERS,
} from "@al-ft/midgard-sdk/test-support/user-history";
import {
  buildEventHistoryDeployments,
  buildTxOrderValidators,
  type EventHistoryContractPair,
} from "@al-ft/midgard-sdk/users";
import {
  Data,
  Emulator,
  fromText,
  generateEmulatorAccount,
  getAddressDetails,
  Lucid,
  type LucidEvolution,
  mintingPolicyToId,
  type Script,
  scriptFromNative,
  type TxSignBuilder,
  type UTxO,
  validatorToAddress,
  validatorToScriptHash,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";

const BLUEPRINT = loadUserHistoryBlueprint();

export const manifestEntry = (
  script: Script,
  scriptHash: string,
  extra: Readonly<Record<string, unknown>> = {},
) => ({
  scriptHash,
  contract: { type: script.type, cborHex: script.script },
  ...extra,
});

export const dummySignature = (): [string, string] => [
  "aa".repeat(32),
  "bb".repeat(64),
];

export const bootstrapClaimEmulator = async (options?: {
  readonly reserveCoins?: readonly bigint[];
}) => {
  const reserveCoins = options?.reserveCoins ?? [30_000_000n];
  const deployer = generateEmulatorAccount({ lovelace: 2_000_000_000n });
  const user = generateEmulatorAccount({ lovelace: 300_000_000n });
  const recipient = generateEmulatorAccount({ lovelace: 5_000_000n });
  const refundTarget = generateEmulatorAccount({ lovelace: 5_000_000n });
  const emulator = new Emulator(
    [deployer, user, recipient, refundTarget],
    USER_HISTORY_PROTOCOL_PARAMETERS,
  );
  const slotConfig = {
    zeroTime: emulator.now() - emulator.slot * 1000,
    zeroSlot: 0,
    slotLength: 1000,
  };
  const lucidFor = async (seedPhrase: string): Promise<LucidEvolution> => {
    const lucid = await Lucid(emulator, "Custom", { slotConfig });
    lucid.selectWallet.fromSeed(seedPhrase);
    return lucid;
  };
  const operator = await lucidFor(deployer.seedPhrase);
  const userLucid = await lucidFor(user.seedPhrase);
  const submit = async (tx: TxSignBuilder) => {
    const txHash = await (await tx.sign.withWallet().complete()).submit();
    emulator.awaitBlock();
    return txHash;
  };

  // Mint initialization nonce + give user extra UTxOs for multiple operations
  const splitHash = await submit(
    await operator
      .newTx()
      .pay.ToAddress(deployer.address, { lovelace: 5_000_000n })
      .pay.ToAddress(user.address, { lovelace: 50_000_000n })
      .pay.ToAddress(user.address, { lovelace: 50_000_000n })
      .pay.ToAddress(user.address, { lovelace: 50_000_000n })
      .complete(),
  );
  const [nonce] = await operator.utxosByOutRef([
    { txHash: splitHash, outputIndex: 0 },
  ]);
  const funding = async () =>
    (await operator.wallet().getUtxos()).filter(
      (u) => u.txHash !== nonce!.txHash || u.outputIndex !== nonce!.outputIndex,
    );

  // Native issuer stands in for one-shot hub, state-queue, and settlement mints
  // while reserve + event-history + retirement run REAL compiled Plutus V3!
  const deployerKeyHash = getAddressDetails(deployer.address).paymentCredential!
    .hash;
  const issuer = scriptFromNative({ type: "sig", keyHash: deployerKeyHash });
  const hubPolicy = mintingPolicyToId(issuer);
  const hubAddress = validatorToAddress("Custom", issuer);
  const stateQueueScript = scriptFromNative({
    type: "all",
    scripts: [{ type: "sig", keyHash: deployerKeyHash }],
  });
  const stateQueuePolicy = mintingPolicyToId(stateQueueScript);
  const stateQueueAddress = validatorToAddress("Custom", stateQueueScript);
  const settlementScript = scriptFromNative({
    type: "any",
    scripts: [{ type: "sig", keyHash: deployerKeyHash }],
  });
  const settlementPolicy = mintingPolicyToId(settlementScript);
  const settlementAddress = validatorToAddress("Custom", settlementScript);

  const pair: EventHistoryContractPair = buildEventHistoryDeployments({
    blueprint: BLUEPRINT,
    network: "Custom",
    hubOraclePolicyId: hubPolicy,
    initializationNonce: nonce!,
    protectionDurationMs: 10_000n,
    bounds: {
      inlineLimitBytes: 512n,
      maxPayloadBytes: 5000n,
      maxPayloadNodes: 512n,
    },
  });
  const { txOrder } = buildTxOrderValidators({
    blueprint: BLUEPRINT,
    network: "Custom",
    hubOraclePolicyId: hubPolicy,
  });
  const reserve = buildReserveValidator(BLUEPRINT, "Custom", {
    hubOracle: { policyId: hubPolicy } as never,
    eventHistory: pair,
  });

  const hubAddressData = Effect.runSync(addressDataFromBech32(hubAddress));
  const hubDatum: HubOracleDatum = {
    registered_operators: hubPolicy,
    active_operators: hubPolicy,
    retired_operators: hubPolicy,
    scheduler: hubPolicy,
    state_queue: stateQueuePolicy,
    fraud_proof_catalogue: hubPolicy,
    fraud_proof: hubPolicy,
    deposit: pair.deposit.list.policyId,
    withdrawal: pair.withdrawal.list.policyId,
    tx_order: txOrder.policyId,
    settlement: settlementPolicy,
    registered_operators_addr: hubAddressData,
    active_operators_addr: hubAddressData,
    retired_operators_addr: hubAddressData,
    scheduler_addr: hubAddressData,
    state_queue_addr: Effect.runSync(addressDataFromBech32(stateQueueAddress)),
    fraud_proof_catalogue_addr: hubAddressData,
    fraud_proof_addr: hubAddressData,
    deposit_addr: Effect.runSync(
      addressDataFromBech32(pair.deposit.list.spendingScriptAddress),
    ),
    withdrawal_addr: Effect.runSync(
      addressDataFromBech32(pair.withdrawal.list.spendingScriptAddress),
    ),
    tx_order_addr: Effect.runSync(
      addressDataFromBech32(txOrder.spendingScriptAddress),
    ),
    settlement_addr: Effect.runSync(addressDataFromBech32(settlementAddress)),
    reserve_addr: Effect.runSync(
      addressDataFromBech32(reserve.spendingScriptAddress),
    ),
    reserve_observer: reserve.withdrawalScriptHash,
  };

  // Mint Hub Oracle + fund initial reserve UTxOs
  const hubUnit = hubPolicy + fromText("MIDGARD_HUB_ORACLE");
  let initTx = operator
    .newTx()
    .collectFrom(await funding())
    .mintAssets({ [hubUnit]: 1n })
    .attach.MintingPolicy(issuer)
    .pay.ToContract(
      hubAddress,
      { kind: "inline", value: Data.to(hubDatum, HubOracleDatum) },
      { lovelace: 10_000_000n, [hubUnit]: 1n },
    );
  for (const lovelace of reserveCoins) {
    initTx = initTx.pay.ToAddress(reserve.spendingScriptAddress, { lovelace });
  }
  await submit(
    await initTx.complete({ coinSelection: false, localUPLCEval: true }),
  );

  // Publish reference scripts for lists, retirement observers, and reserve
  const refScriptsToPublish: readonly {
    readonly key: string;
    readonly role: string;
    readonly script: Script;
  }[] = [
    {
      key: "depositSpend",
      role: "deposit spending",
      script: pair.deposit.list.spendingScript,
    },
    {
      key: "depositHistoryRetirementWithdraw",
      role: "deposit history retirement",
      script: pair.deposit.retirement.withdrawalScript,
    },
    {
      key: "withdrawalSpend",
      role: "withdrawal spending",
      script: pair.withdrawal.list.spendingScript,
    },
    {
      key: "withdrawalHistoryRetirementWithdraw",
      role: "withdrawal history retirement",
      script: pair.withdrawal.retirement.withdrawalScript,
    },
    {
      key: "reserveSpend",
      role: "reserve spending",
      script: reserve.spendingScript,
    },
    {
      key: "reserveWithdraw",
      role: "reserve observer",
      script: reserve.withdrawalScript,
    },
  ];
  for (const item of refScriptsToPublish) {
    await submit(
      await operator
        .newTx()
        .collectFrom(await funding())
        .pay.ToAddressWithData(
          hubAddress,
          undefined,
          { lovelace: 50_000_000n },
          item.script,
        )
        .complete({ coinSelection: false, localUPLCEval: true }),
    );
  }
  const published = await operator.utxosAt(hubAddress);
  const refByHash = (hash: string): UTxO => {
    const found = published.find(
      (u) => u.scriptRef != null && validatorToScriptHash(u.scriptRef) === hash,
    );
    if (!found) throw new Error(`Missing reference script ${hash}`);
    return found;
  };
  const depListRef = refByHash(pair.deposit.list.policyId);
  const wdListRef = refByHash(pair.withdrawal.list.policyId);
  const depRetireRef = refByHash(pair.deposit.retirement.withdrawalScriptHash);
  const wdRetireRef = refByHash(
    pair.withdrawal.retirement.withdrawalScriptHash,
  );
  const reserveSpendRef = refByHash(reserve.spendingScriptHash);
  const reserveWithdrawRef = refByHash(reserve.withdrawalScriptHash);

  // Register stake credentials for list observers & reserve observer via real publish handlers,
  // and register retirement observers on emulator chain (same as deployment StakeRegCert).
  const registerTx = operator
    .newTx()
    .collectFrom(await funding())
    .readFrom([depListRef, wdListRef, reserveWithdrawRef])
    .register.Stake(
      scriptRewardAddress("Custom", pair.deposit.list.withdrawalScript),
      Data.void(),
    )
    .register.Stake(
      scriptRewardAddress("Custom", pair.withdrawal.list.withdrawalScript),
      Data.void(),
    )
    .register.Stake(
      scriptRewardAddress("Custom", reserve.withdrawalScript),
      Data.void(),
    );
  await submit(
    await registerTx.complete({ coinSelection: false, localUPLCEval: true }),
  );
  for (const retirementScript of [
    pair.deposit.retirement.withdrawalScript,
    pair.withdrawal.retirement.withdrawalScript,
  ]) {
    emulator.chain[scriptRewardAddress("Custom", retirementScript)] = {
      registeredStake: true,
      delegation: { poolId: null, rewards: 0n },
    };
  }

  // Initialize deposit & withdrawal linked lists
  const start = emulator.now();
  await submit(
    await appendEventHistoryInitialization(
      operator,
      operator.newTx().collectFrom([...(await funding()), nonce!]),
      {
        contracts: pair,
        nonce: nonce!,
        validFrom: start,
        validTo: start + 10_000,
        referenceScripts: {
          deposit: depListRef,
          withdrawal: wdListRef,
        },
      },
    ).complete({ coinSelection: false, localUPLCEval: true }),
  );
  emulator.awaitSlot(25);

  const userContracts = {
    hubOracle: {
      spendingScriptCBOR: issuer.script,
      spendingScript: issuer,
      spendingScriptHash: hubPolicy,
      spendingScriptAddress: hubAddress,
      mintingScriptCBOR: issuer.script,
      mintingScript: issuer,
      policyId: hubPolicy,
    },
    eventHistory: pair,
    deposit: pair.deposit.list,
    withdrawal: pair.withdrawal.list,
  };

  return {
    deployer,
    user,
    recipient,
    refundTarget,
    emulator,
    slotConfig,
    operator,
    userLucid,
    submit,
    nonce: nonce!,
    funding,
    issuer,
    hubPolicy,
    hubAddress,
    stateQueueScript,
    stateQueuePolicy,
    stateQueueAddress,
    settlementScript,
    settlementPolicy,
    settlementAddress,
    pair,
    txOrder,
    reserve,
    depListRef,
    depRetireRef,
    wdListRef,
    wdRetireRef,
    reserveSpendRef,
    reserveWithdrawRef,
    userContracts,
  };
};
