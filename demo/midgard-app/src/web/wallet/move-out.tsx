import { useQueryClient } from "@tanstack/react-query";
import { useState } from "react";

import { type PreparedWithdrawal } from "../activity.js";
import { appApi } from "../app-api.js";
import { forgetActivity, sendRecorded } from "../asked.js";
import { type Account } from "../chain/account.js";
import { Ada, Code, useAction, Wait } from "../components/ui.js";
import { config } from "../config.js";
import { editableAda, formatAda, formatDuration, parseAda } from "../format.js";
import { loadChain } from "../load-chain.js";
import { type Coin, coinId } from "../node-api.js";
import { nodeApi, useNow } from "../queries.js";
import { type ConnectedWallet, useSession } from "../session.js";
import { UserError } from "../user-error.js";
import { sendFromWallet } from "./cardano-transaction.js";
import { useDoors } from "./doors.js";
import { AmountField, Facts, Held, Sent, Submit } from "./form-parts.js";
import {
  type Funds,
  readFunds,
  useActivity,
  useFunds,
  useProgress,
} from "./funds.js";

/** Cardano keeps about 1 ada in any payment, so less could not be paid out. */
const MIN_WITHDRAWAL = 2_000_000n;

type Requested = {
  readonly lovelace: bigint;
  readonly heldLovelace: bigint;
  readonly inclusionTime: number;
};

/** Asks Cardano to pay out one whole coin, signed here by its owner. */
const requestPayout = async ({
  wallet,
  account,
  coin,
  onStep,
}: {
  readonly wallet: ConnectedWallet;
  readonly account: Account;
  readonly coin: Pick<Coin, "txHash" | "outputIndex" | "lovelace">;
  readonly onStep: (step: string) => void;
}): Promise<Requested> => {
  const chain = await loadChain();
  const l1Address = wallet.address;
  const built = await sendFromWallet({
    wallet,
    address: account.address,
    build: async (coins) =>
      appApi.buildWithdrawal({
        ...coins,
        ...(await chain.signWithdrawal({
          node: await chain.withdrawalNode(),
          hubOraclePolicyId: config.hubOraclePolicyId,
          account,
          coin,
          l1Address,
        })),
      }),
    describe: (event) => ({
      ...event,
      kind: "withdrawal",
      lovelace: coin.lovelace.toString(),
      coin: coinId(coin),
    }),
    onStep,
  });
  return {
    lovelace: coin.lovelace,
    heldLovelace: BigInt(built.heldLovelace),
    inclusionTime: built.inclusionTime,
  };
};

const ConfirmPrepared = ({
  walletName,
  address,
  prepared,
  busy,
  step,
  error,
  onContinue,
}: {
  readonly walletName: string;
  readonly address: string;
  readonly prepared: PreparedWithdrawal;
  readonly busy: boolean;
  readonly step: string;
  readonly error: unknown;
  readonly onContinue: () => void;
}) => {
  const progress = useProgress(address, prepared);
  const written = progress.stages[1]?.state === "done";
  const lovelace = BigInt(prepared.lovelace);
  return (
    <form
      className="form"
      onSubmit={(event) => {
        event.preventDefault();
        onContinue();
      }}
    >
      <p className="review-amount">
        <Ada lovelace={lovelace} />
      </p>
      <ol className="steps" aria-label="Moving funds to Cardano">
        <li data-state={written ? "done" : "current"}>
          <strong>
            {written ? "Set aside" : "Setting this amount aside on Midgard"}
          </strong>
          <span>
            {written
              ? "Written to Cardano"
              : "Ready once the next Midgard block is written to Cardano, usually within minutes. You can leave and come back."}
          </span>
        </li>
        <li data-state={written ? "current" : "ahead"}>
          <strong>Ask Cardano to pay it out</strong>
          <span>Your wallet approves this part.</span>
        </li>
        <li data-state="ahead">
          <strong>
            Paid to you after <Wait for="blockMaturityMs" />
          </strong>
          <span>By itself, to your Cardano wallet.</span>
        </li>
      </ol>
      {written ? (
        <Submit tone="cardano" busy={busy} step={step} error={error}>
          Continue in {walletName}
        </Submit>
      ) : null}
      <button
        type="button"
        className="button-quiet"
        disabled={busy}
        onClick={() => forgetActivity(address, prepared.txHash)}
      >
        Keep it on Midgard instead
      </button>
    </form>
  );
};

/** A coin that is already the wanted amount needs no setting aside. */
const exactCoin = (funds: Funds, lovelace: bigint): Coin | undefined =>
  funds.coins.find(
    (coin) =>
      coin.plain &&
      coin.lovelace === lovelace &&
      !funds.reserved.has(coinId(coin)),
  );

export const MoveOut = ({ wallet }: { readonly wallet: ConnectedWallet }) => {
  const { accountAddress } = useSession();
  const { openAccount } = useDoors();
  const funds = useFunds(accountAddress);
  const queries = useQueryClient();
  const waiting = useActivity(accountAddress)
    .items.map(({ item }) => item)
    .find(
      (item): item is PreparedWithdrawal =>
        item.kind === "prepared-withdrawal" && item.failed === undefined,
    );
  // Its request takes its place in the activity before it is through.
  const [continuing, setContinuing] = useState<PreparedWithdrawal | null>(null);
  const prepared = continuing ?? waiting;
  const { busy, error, run, clear } = useAction();
  const [amount, setAmount] = useState("");
  const [everything, setEverything] = useState(false);
  const [step, setStep] = useState("");
  const [requested, setRequested] = useState<Requested | null>(null);
  const now = useNow();

  const start = async () => {
    const lovelace = parseAda(amount);
    if (lovelace < MIN_WITHDRAWAL)
      throw new UserError("Move at least 2 ADA at a time.");
    setStep("Opening your Midgard account");
    const account = await openAccount();
    if (account === null) return;
    const held = await readFunds(account.address);
    const exact = exactCoin(held, lovelace);
    if (exact !== undefined) {
      const [status] = await nodeApi.transactionStatuses([exact.txHash]);
      // Not listed: a deposit made it, so Cardano already knows it.
      if (status?.status === "committed" || status?.status === "not_found") {
        setRequested(
          await requestPayout({
            wallet,
            account,
            coin: exact,
            onStep: setStep,
          }),
        );
        return;
      }
    }
    setStep("Setting the amount aside");
    const chain = await loadChain();
    const payment = await chain.preparePayment(
      await chain.midgardProvider(),
      account,
      {
        to: account.address,
        lovelace,
        everything,
        reserved: held.reserved,
      },
    );
    if (payment.lovelace < MIN_WITHDRAWAL)
      throw new UserError("Move at least 2 ADA at a time.");
    await sendRecorded(
      account.address,
      {
        kind: "prepared-withdrawal",
        at: Date.now(),
        lovelace: payment.lovelace.toString(),
        txHash: payment.txHash,
        coin: coinId({ txHash: payment.txHash, outputIndex: 0 }),
      },
      payment.submit,
    );
    void queries.invalidateQueries({ queryKey: ["coins"] });
    setAmount("");
    setEverything(false);
  };

  const payOut = async (item: PreparedWithdrawal) => {
    setStep("Opening your Midgard account");
    const account = await openAccount();
    if (account === null) return;
    const { coins } = await readFunds(account.address);
    const coin = coins.find((entry) => coinId(entry) === item.coin);
    if (coin === undefined)
      throw new UserError(
        "The amount set aside is no longer there. Choose “Keep it on Midgard instead”, then start again.",
      );
    setContinuing(item);
    try {
      setRequested(
        await requestPayout({ wallet, account, coin, onStep: setStep }),
      );
      forgetActivity(account.address, item.txHash);
    } finally {
      setContinuing(null);
    }
  };

  if (requested !== null)
    return (
      <Sent
        title={
          <>
            <Ada lovelace={requested.lovelace} /> is coming to Cardano
          </>
        }
        again="Move more"
        onAgain={() => setRequested(null)}
      >
        <p>
          A Midgard block takes it in about{" "}
          {formatDuration(Math.max(0, requested.inclusionTime - now))}, and{" "}
          <Wait for="blockMaturityMs" /> after that it is paid to your wallet by
          itself. There is nothing left to do.
        </p>
        <Held lovelace={requested.heldLovelace} />
      </Sent>
    );
  if (prepared !== undefined && accountAddress !== null)
    return (
      <ConfirmPrepared
        walletName={wallet.name}
        address={accountAddress}
        prepared={prepared}
        busy={busy}
        step={step}
        error={error}
        onContinue={() => void run(() => payOut(prepared))}
      />
    );
  return (
    <form
      className="form"
      onSubmit={(event) => {
        event.preventDefault();
        void run(start);
      }}
    >
      <AmountField
        label="Amount to move to Cardano"
        value={amount}
        disabled={busy}
        everything={everything}
        onChange={(text) => {
          setAmount(text);
          setEverything(false);
          clear();
        }}
        onEverything={() => {
          setAmount(editableAda(funds.data?.spendable ?? 0n));
          setEverything(true);
          clear();
        }}
        available={
          funds.data === undefined
            ? "Your Midgard balance shows here"
            : `${formatAda(funds.data.spendable)} ADA on Midgard`
        }
      />
      <Facts
        rows={[
          [
            "Arrives",
            <span key="arrives">
              About <Wait for="blockMaturityMs" /> after you ask
            </span>,
          ],
          [
            "To",
            <Code
              key="to"
              text={wallet.address}
              label="Your Cardano address"
            />,
          ],
        ]}
      />
      <details className="more">
        <summary>
          Why <Wait for="blockMaturityMs" />?
        </summary>
        <p>
          Anyone may check a Midgard block and prove it wrong before Cardano
          pays out from it. That time is what keeps your funds safe, and it is
          the same for everyone.
        </p>
      </details>
      <Submit tone="cardano" busy={busy} step={step} error={error}>
        Move funds to Cardano
      </Submit>
    </form>
  );
};
