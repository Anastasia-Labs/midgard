import { useQueryClient } from "@tanstack/react-query";
import { useId, useState } from "react";

import { sendRecorded } from "../asked.js";
import { type PreparedPayment, type Recipient } from "../chain/index.js";
import { Ada, Code, Note, useAction } from "../components/ui.js";
import { editableAda, formatAda, parseAda } from "../format.js";
import { loadChain } from "../load-chain.js";
import { useSession } from "../session.js";
import { UserError } from "../user-error.js";
import { useDoors } from "./doors.js";
import { AmountField, Facts, Sent, Submit } from "./form-parts.js";
import { readFunds, useFunds } from "./funds.js";

type Review = {
  readonly payment: PreparedPayment;
  readonly recipient: Recipient;
  readonly from: string;
};

type Result = {
  readonly txHash: string;
  readonly lovelace: bigint;
  /** How long Midgard took to accept it; null when it never answered. */
  readonly acceptedInMs: number | null;
};

const ReviewSend = ({
  review: { payment, recipient, from },
  onSent,
  onBack,
}: {
  readonly review: Review;
  readonly onSent: (result: Result) => void;
  readonly onBack: () => void;
}) => {
  const { busy, error, run } = useAction();
  const queries = useQueryClient();
  const [understood, setUnderstood] = useState(recipient.opensHere);
  return (
    <form
      className="form"
      onSubmit={(event) => {
        event.preventDefault();
        void run(async () => {
          const start = performance.now();
          const outcome = await sendRecorded(
            from,
            {
              kind: "send",
              at: Date.now(),
              lovelace: payment.lovelace.toString(),
              fee: payment.fee.toString(),
              to: recipient.address,
              txHash: payment.txHash,
            },
            payment.submit,
          );
          void queries.invalidateQueries({ queryKey: ["coins"] });
          onSent({
            txHash: payment.txHash,
            lovelace: payment.lovelace,
            acceptedInMs:
              outcome === "accepted" ? performance.now() - start : null,
          });
        });
      }}
    >
      <p className="review-amount">
        <Ada lovelace={payment.lovelace} />
      </p>
      <Facts
        rows={[
          [
            "To",
            <Code key="to" text={recipient.address} label="Recipient" full />,
          ],
          ["Network fee", <Ada key="fee" lovelace={payment.fee} />],
          [
            "Total",
            <Ada key="total" lovelace={payment.lovelace + payment.fee} />,
          ],
        ]}
      />
      {recipient.opensHere ? null : (
        <Note tone="warning" title="This looks like a Cardano wallet address">
          <p>
            Its owner cannot open it on Midgard with this site, and nobody can
            undo a send. Ask them for the address on their Midgard account.
          </p>
          <label className="check">
            <input
              type="checkbox"
              checked={understood}
              onChange={(event) => setUnderstood(event.target.checked)}
            />
            <span>The owner can use this address on Midgard</span>
          </label>
        </Note>
      )}
      {understood ? (
        <Submit tone="midgard" busy={busy} step="Sending" error={error}>
          Send now
        </Submit>
      ) : null}
      <button
        type="button"
        className="button-quiet"
        disabled={busy}
        onClick={onBack}
      >
        Back
      </button>
    </form>
  );
};

export const Send = () => {
  const { accountAddress } = useSession();
  const { openAccount } = useDoors();
  const funds = useFunds(accountAddress);
  const recipientId = useId();
  const { busy, error, run, clear } = useAction();
  const [to, setTo] = useState("");
  const [amount, setAmount] = useState("");
  const [everything, setEverything] = useState(false);
  const [review, setReview] = useState<Review | null>(null);
  const [result, setResult] = useState<Result | null>(null);

  const prepare = async () => {
    const chain = await loadChain();
    const recipient = chain.readRecipient(to);
    const lovelace = everything ? 0n : parseAda(amount);
    const account = await openAccount();
    if (account === null) return;
    if (recipient.address === account.address)
      throw new UserError("That is your own address.");
    const { reserved } = await readFunds(account.address);
    const payment = await chain.preparePayment(
      await chain.midgardProvider(),
      account,
      { to: recipient.address, lovelace, everything, reserved },
    );
    setReview({ payment, recipient, from: account.address });
  };

  if (result !== null)
    return (
      <Sent
        title={
          <>
            <Ada lovelace={result.lovelace} />{" "}
            {result.acceptedInMs === null ? "is being sent" : "sent"}
          </>
        }
        again="Send again"
        onAgain={() => setResult(null)}
      >
        <p>
          {result.acceptedInMs === null
            ? "Midgard did not answer in time. Do not send it again yet: the activity below shows whether it went through."
            : `Midgard accepted it in ${Math.max(0.1, result.acceptedInMs / 1_000).toFixed(1)} seconds, and the recipient can spend it now.`}
        </p>
        <p>
          <Code
            text={result.txHash}
            label="Transaction"
            href={`/tx/${result.txHash}`}
            copy
          />
        </p>
      </Sent>
    );
  if (review !== null)
    return (
      <ReviewSend
        review={review}
        onBack={() => setReview(null)}
        onSent={(next) => {
          setReview(null);
          setResult(next);
          setTo("");
          setAmount("");
          setEverything(false);
        }}
      />
    );
  return (
    <form
      className="form"
      onSubmit={(event) => {
        event.preventDefault();
        void run(prepare);
      }}
    >
      <label className="field" htmlFor={recipientId}>
        <span>Recipient's Midgard address</span>
        <input
          id={recipientId}
          type="text"
          autoComplete="off"
          spellCheck={false}
          placeholder="addr_test1…"
          value={to}
          disabled={busy}
          onChange={(event) => {
            setTo(event.target.value);
            clear();
          }}
        />
      </label>
      <AmountField
        label="Amount to send"
        value={amount}
        disabled={busy}
        everything={everything}
        onChange={(text) => {
          setAmount(text);
          setEverything(false);
          clear();
        }}
        onEverything={() => {
          setEverything(true);
          setAmount(editableAda(funds.data?.spendable ?? 0n));
          clear();
        }}
        available={
          funds.data === undefined
            ? "Your Midgard balance shows here"
            : `${formatAda(funds.data.spendable)} ADA to spend${everything ? ", less the fee" : ""}`
        }
      />
      <Facts
        rows={[
          ["Arrives", "In about a second"],
          ["Network fee", "Shown before you send"],
        ]}
      />
      <Submit
        tone="midgard"
        busy={busy}
        step="Preparing the transaction"
        error={error}
      >
        Review
      </Submit>
    </form>
  );
};
