import { useQueryClient } from "@tanstack/react-query";
import { useState } from "react";

import { type BuiltTransaction } from "../../shared/api.js";
import { activityId } from "../activity.js";
import { appApi } from "../app-api.js";
import { recordActivity } from "../asked.js";
import { Ada, useAction, Wait } from "../components/ui.js";
import { formatAda, formatDuration, parseAda } from "../format.js";
import { progressOf } from "../progress.js";
import { useCardanoBalance, useTiming } from "../queries.js";
import { type ConnectedWallet, useSession } from "../session.js";
import { UserError } from "../user-error.js";
import { sendFromWallet } from "./cardano-transaction.js";
import { useDoors } from "./doors.js";
import { AmountField, Facts, Held, Sent, Submit } from "./form-parts.js";
import { useActivity } from "./funds.js";

/** Less could not be moved on or back out once it arrives. */
const MIN_DEPOSIT = 2_000_000n;

export const MoveIn = ({ wallet }: { readonly wallet: ConnectedWallet }) => {
  const { accountAddress } = useSession();
  const { openAccount } = useDoors();
  const balance = useCardanoBalance(wallet);
  const queries = useQueryClient();
  const { busy, error, run, clear } = useAction();
  const [amount, setAmount] = useState("");
  const [step, setStep] = useState("");
  const [sent, setSent] = useState<
    (BuiltTransaction & { readonly lovelace: bigint }) | null
  >(null);

  const move = async () => {
    const lovelace = parseAda(amount);
    if (lovelace < MIN_DEPOSIT)
      throw new UserError(
        "Move at least 2 ADA, so you can move it back later.",
      );
    if (balance.data !== undefined && lovelace > balance.data)
      throw new UserError(
        `Your Cardano wallet holds ${formatAda(balance.data)} ADA.`,
      );
    setStep("Opening your Midgard account");
    const l2Address = accountAddress ?? (await openAccount())?.address;
    if (l2Address === undefined) return;
    const built = await sendFromWallet(
      wallet,
      (coins) =>
        appApi.buildDeposit({
          ...coins,
          l2Address,
          lovelace: lovelace.toString(),
        }),
      setStep,
    );
    recordActivity(l2Address, {
      kind: "deposit",
      at: Date.now(),
      lovelace: lovelace.toString(),
      eventId: built.eventId,
      l1TxHash: built.txHash,
      inclusionTime: built.inclusionTime,
      expiresAt: built.expiresAt,
    });
    setSent({ ...built, lovelace });
    setAmount("");
    void queries.invalidateQueries({ queryKey: ["cardano-balance"] });
  };

  const entry = useActivity(accountAddress).items.find(
    ({ item }) => activityId(item) === sent?.eventId,
  );
  const timing = useTiming();
  const progress =
    entry === undefined
      ? undefined
      : progressOf(
          entry.item,
          "observation" in entry ? entry.observation : undefined,
          Date.now(),
          timing,
        );

  if (sent !== null)
    return (
      <Sent
        title={
          <>
            <Ada lovelace={sent.lovelace} />{" "}
            {progress?.outcome === undefined
              ? "is on its way"
              : progress.outcome === "done"
                ? "arrived"
                : "did not move"}
          </>
        }
        again="Move more"
        onAgain={() => setSent(null)}
      >
        {progress?.outcome === undefined ? (
          <>
            <p>
              It reaches your Midgard balance in about{" "}
              {formatDuration(Math.max(0, sent.inclusionTime - Date.now()))}.
              You can close this page; it arrives either way.
            </p>
            <Held lovelace={BigInt(sent.heldLovelace)} />
          </>
        ) : (
          <p>
            {progress.outcome === "done"
              ? "It is in your Midgard balance, ready to send."
              : `${progress.headline}.`}
          </p>
        )}
      </Sent>
    );
  return (
    <form
      className="form"
      onSubmit={(event) => {
        event.preventDefault();
        void run(move);
      }}
    >
      <AmountField
        label="Amount to move to Midgard"
        value={amount}
        disabled={busy}
        onChange={(text) => {
          setAmount(text);
          clear();
        }}
        available={
          balance.data === undefined
            ? "Reading your wallet"
            : `${formatAda(balance.data)} ADA in ${wallet.name}`
        }
      />
      <Facts
        rows={[
          [
            "Arrives",
            <span key="arrives">
              After about <Wait for="eventWaitMs" />
            </span>,
          ],
          ["You receive", "The same amount, on Midgard"],
          ["Cardano fee", `${wallet.name} shows it first`],
        ]}
      />
      <Submit tone="midgard" busy={busy} step={step} error={error}>
        Move funds to Midgard
      </Submit>
    </form>
  );
};
