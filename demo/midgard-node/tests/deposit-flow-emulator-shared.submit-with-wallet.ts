import { outRefLabel } from "@al-ft/midgard-core/out-ref";
import * as SDK from "@al-ft/midgard-sdk/users";
import {
  CML,
  type LucidEvolution,
  type TxSignBuilder,
  type UTxO,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";
import { vi } from "vitest";

import {
  describeProviderOutRefStates,
  type EmulatorFixture,
  isEmulatorProvider,
  isProviderVisibleUnspent,
} from "./deposit-flow-emulator-shared.make-fixture.js";
import { collectSortedInputOutRefs } from "./helpers/tx-inspection.js";

export const providerVisibleWalletUtxos = async (
  lucid: LucidEvolution,
): Promise<UTxO[]> => {
  const walletAddress = await lucid.wallet().address();
  const provider = lucid.config().provider as {
    readonly ledger?: Record<
      string,
      { readonly utxo?: UTxO; readonly spent?: boolean } | undefined
    >;
    readonly mempool?: Record<
      string,
      { readonly utxo?: UTxO; readonly spent?: boolean } | undefined
    >;
  };
  const visibleProviderEntries = [
    ...Object.values(provider.ledger ?? {}),
    ...Object.values(provider.mempool ?? {}),
  ];
  if (visibleProviderEntries.length > 0) {
    return visibleProviderEntries.flatMap((entry) => {
      if (
        entry === undefined ||
        entry.spent === true ||
        entry.utxo === undefined ||
        entry.utxo.address !== walletAddress
      ) {
        return [];
      }
      return [entry.utxo];
    });
  }
  return (await lucid.utxosAt(walletAddress)).filter((utxo) =>
    isProviderVisibleUnspent(lucid, utxo),
  );
};

/**
 * Runs `use` with the wallet's view pinned to the coins the provider shows
 * now, and releases the pin when `use` settles. Node programs read the wallet
 * afresh and maintain no pin, so a pin left behind would go stale at their
 * next spend.
 */
const withProviderVisibleWalletUtxos = async <A>(
  lucid: LucidEvolution,
  use: () => Promise<A>,
): Promise<A> => {
  try {
    if (typeof lucid.overrideUTxOs === "function") {
      lucid.overrideUTxOs(await providerVisibleWalletUtxos(lucid));
    }
    return await use();
  } finally {
    lucid.clearUTxOOverride();
  }
};

export const isPlainPureAdaUtxo = (utxo: UTxO): boolean =>
  utxo.scriptRef === undefined &&
  Object.entries(utxo.assets).every(
    ([unit, quantity]) => unit === "lovelace" || quantity === 0n,
  );

export const ensureSeparateCollateralUtxo = async (
  lucid: LucidEvolution,
): Promise<void> => {
  const walletAddress = await lucid.wallet().address();
  const pureAdaUtxos = (await providerVisibleWalletUtxos(lucid))
    .filter(isPlainPureAdaUtxo)
    .filter((utxo) => (utxo.assets.lovelace ?? 0n) >= 20_000_000n)
    .sort((left, right) => {
      const leftLovelace = left.assets.lovelace ?? 0n;
      const rightLovelace = right.assets.lovelace ?? 0n;
      if (leftLovelace === rightLovelace) {
        return outRefLabel(left).localeCompare(outRefLabel(right));
      }
      return leftLovelace > rightLovelace ? -1 : 1;
    });
  if (pureAdaUtxos.length >= 2) {
    return;
  }
  const source = pureAdaUtxos[0];
  if (source === undefined) {
    throw new Error("Operator wallet has no pure ADA UTxO to split");
  }
  // The pin lasts for this build only.
  const splitTx = await withProviderVisibleWalletUtxos(lucid, () =>
    lucid
      .newTx()
      .collectFrom([source])
      .pay.ToAddress(walletAddress, { lovelace: 8_000_000n })
      .pay.ToAddress(walletAddress, { lovelace: 8_000_000n })
      .addSigner(walletAddress)
      .complete({ localUPLCEval: true }),
  );
  await submitWithWallet(lucid, splitTx);
};

export const submitWithWallet = async (
  lucid: LucidEvolution,
  tx: TxSignBuilder,
): Promise<string> => {
  // The wallet signs for the inputs its view holds; the pin lasts for the
  // signature only.
  const signed = await withProviderVisibleWalletUtxos(lucid, () =>
    tx.sign.withWallet().complete(),
  );
  const txHash = signed.toHash();
  const signedTx = CML.Transaction.from_cbor_hex(signed.toCBOR());
  const signedInputs = collectSortedInputOutRefs(signedTx.body().inputs()).map(
    outRefLabel,
  );
  const signedReferenceInputs =
    signedTx.body().reference_inputs() === undefined
      ? []
      : collectSortedInputOutRefs(signedTx.body().reference_inputs()!).map(
          outRefLabel,
        );
  const signedCollateralInputs =
    signedTx.body().collateral_inputs() === undefined
      ? []
      : collectSortedInputOutRefs(signedTx.body().collateral_inputs()!).map(
          outRefLabel,
        );
  const plutusV3Scripts = signedTx.witness_set().plutus_v3_scripts();
  const witnessHashes =
    plutusV3Scripts === undefined
      ? []
      : Array.from({ length: Number(plutusV3Scripts.len()) }, (_value, index) =>
          plutusV3Scripts.get(index).hash().to_hex(),
        );
  const result = await signed.submitSafe();
  if (result._tag === "Left") {
    const provider = lucid.config().provider;
    const extraneousScriptHash = result.left.message.match(
      /Extraneous plutus script\. Script hash: ([0-9a-fA-F]{56})/,
    )?.[1];
    if (extraneousScriptHash !== undefined && isEmulatorProvider(provider)) {
      const emulatorCompatibleTxCbor = stripPlutusV3WitnessByHash({
        txCbor: signed.toCBOR(),
        witnessHash: extraneousScriptHash.toLowerCase(),
      });
      const submittedHash = await provider.submitTx(emulatorCompatibleTxCbor);
      await lucid.awaitTx(submittedHash);
      return submittedHash;
    }
    throw new Error(
      [
        `Reserve/payout submission failed for tx=${txHash}`,
        `provider_error=${result.left.message}`,
        `signed_inputs=${signedInputs.join(",")}`,
        `signed_reference_inputs=${signedReferenceInputs.join(",")}`,
        `signed_collateral_inputs=${signedCollateralInputs.join(",")}`,
        `provider_input_states=${JSON.stringify(
          describeProviderOutRefStates(lucid, signedInputs),
        )}`,
        `provider_ref_states=${JSON.stringify(
          describeProviderOutRefStates(lucid, signedReferenceInputs),
        )}`,
        `provider_collateral_states=${JSON.stringify(
          describeProviderOutRefStates(lucid, signedCollateralInputs),
        )}`,
        `tx_cbor_bytes=${signed.toCBOR().length / 2}`,
        `plutus_v3_witness_hashes=${witnessHashes.join(",")}`,
      ].join("\n"),
    );
  }
  await lucid.awaitTx(result.right);
  return result.right;
};

/**
 * The emulator refuses a transaction whose witness set carries a Plutus V3
 * script it counts as extraneous ("Extraneous plutus script"). This drops
 * exactly that one script witness so the emulator accepts the transaction.
 */
export const stripPlutusV3WitnessByHash = ({
  txCbor,
  witnessHash,
}: {
  readonly txCbor: string;
  readonly witnessHash: string;
}): string => {
  const tx = CML.Transaction.from_cbor_hex(txCbor);
  const witnessSet = tx.witness_set();
  const scripts = witnessSet.plutus_v3_scripts();
  if (scripts === undefined) {
    throw new Error(
      `Cannot drop the extraneous script witness; tx has no Plutus V3 witnesses for hash=${witnessHash}`,
    );
  }

  const filteredScripts = CML.PlutusV3ScriptList.new();
  let removed = 0;
  for (let index = 0; index < scripts.len(); index += 1) {
    const script = scripts.get(index);
    if (script.hash().to_hex() === witnessHash) {
      removed += 1;
      continue;
    }
    filteredScripts.add(script);
  }
  if (removed !== 1) {
    throw new Error(
      `Expected to drop exactly one extraneous script witness for hash=${witnessHash}, removed=${removed.toString()}`,
    );
  }

  witnessSet.set_plutus_v3_scripts(filteredScripts);
  return CML.Transaction.new(
    tx.body(),
    witnessSet,
    tx.is_valid(),
    tx.auxiliary_data(),
  ).to_cbor_hex();
};

/** Advance the isolated ledger past actual pointer protection before freezing
 * Date for a synchronous emulator admission. Real submissions wait on the clock. */
export const advanceHistoryAdmissionClock = async (
  fixture: EmulatorFixture,
  kind: "deposit" | "withdrawal",
) => {
  const deployment = SDK.eventHistoryDeploymentFromContracts(
    SDK.requireEventHistoryContracts(fixture.contracts)[kind],
  );
  const nodes = SDK.authenticateHistoryNodes(
    await fixture.depositorLucid.utxosAt(deployment.address),
    deployment,
  );
  if (!nodes.some(({ key }) => key === null))
    throw new Error("History admission requires its initialized root");
  const protectedUntil = nodes.reduce(
    (latest, { node }) =>
      node.protected_until > latest ? node.protected_until : latest,
    0n,
  );
  const readyAt = Number(protectedUntil) + 60_000;
  if (!Number.isSafeInteger(readyAt))
    throw new Error("History protection exceeds the emulator clock range");
  await advanceEmulatorPastUnixTime(fixture, readyAt);
  vi.setSystemTime(new Date(fixture.emulator.now()));
};

/**
 * The user's own submission run against the emulator: a fresh in-memory
 * attempt store, the depositor's wallet as the address-indexed view, and a
 * clock whose sleeps advance the emulator instead of wall time. Date is set
 * to the emulator's clock afterwards, as the node programs read it.
 */
export const runUserSubmissionOnEmulator = async (
  fixture: EmulatorFixture,
  run: (
    view: SDK.UserL1View,
    options: SDK.UserSubmissionOptions,
  ) => Effect.Effect<
    SDK.UserSubmissionOutcome,
    SDK.UserSubmissionError | SDK.UserSubmissionPending
  >,
): Promise<SDK.UserSubmissionOutcome> => {
  await ensureSeparateCollateralUtxo(fixture.depositorLucid);
  const attempts: SDK.UserSubmissionAttempt[] = [];
  const store: SDK.UserSubmissionStore = {
    latest: async () => attempts.at(-1),
    append: async (attempt) => {
      if (attempts.some((recorded) => recorded.attempt === attempt.attempt))
        return "lost";
      attempts.push(attempt);
      return "created";
    },
  };
  const outcome = await Effect.runPromise(
    run(
      {
        lucid: fixture.depositorLucid,
        indexedSlot: async () => fixture.emulator.slot,
      },
      {
        store,
        deadlineMs: fixture.emulator.now() + 3_600_000,
        now: () => fixture.emulator.now(),
        sleep: async (ms) => {
          fixture.emulator.awaitSlot(Math.max(1, Math.ceil(ms / 1000)));
        },
      },
    ),
  );
  vi.setSystemTime(new Date(fixture.emulator.now()));
  return outcome;
};

export const submitDepositWithDiagnostics = async (
  fixture: EmulatorFixture,
  config: {
    readonly l2Address: string;
    readonly l2Datum: string | null;
    readonly lovelace: bigint;
    readonly additionalAssets: Readonly<Record<string, bigint>>;
  },
): Promise<string> => {
  const outcome = await runUserSubmissionOnEmulator(fixture, (view, options) =>
    SDK.submitDepositProgram(
      view,
      fixture.contracts,
      { ...config, referenceScripts: fixture.referenceScripts.deposit },
      options,
    ),
  );
  return outcome.admissionTxHash;
};

export const advanceEmulatorPastUnixTime = async (
  fixture: Pick<EmulatorFixture, "emulator">,
  unixTimeMs: number,
) => {
  while (fixture.emulator.now() <= unixTimeMs) {
    fixture.emulator.awaitSlot(1);
  }
};
