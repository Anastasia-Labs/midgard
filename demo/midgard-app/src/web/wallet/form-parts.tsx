import { type ReactNode, useId } from "react";

import { Ada, Note } from "../components/ui.js";
import { describeError } from "../user-error.js";

export const AmountField = ({
  label,
  value,
  onChange,
  available,
  onEverything,
  everything = false,
  disabled,
}: {
  readonly label: string;
  readonly value: string;
  readonly onChange: (text: string) => void;
  /** What there is to move, in words. */
  readonly available: ReactNode;
  readonly onEverything?: () => void;
  readonly everything?: boolean;
  readonly disabled: boolean;
}) => {
  const id = useId();
  return (
    <div className="amount">
      <label htmlFor={id}>{label}</label>
      <div className="amount-box">
        <input
          id={id}
          type="text"
          inputMode="decimal"
          autoComplete="off"
          placeholder="0"
          aria-describedby={`${id}-available`}
          value={value}
          disabled={disabled}
          onChange={(event) => onChange(event.target.value)}
        />
        <span aria-hidden="true">ADA</span>
      </div>
      <div className="amount-foot">
        <span id={`${id}-available`}>{available}</span>
        {onEverything === undefined ? null : (
          <button
            type="button"
            className="link-button"
            aria-pressed={everything}
            disabled={disabled}
            onClick={onEverything}
          >
            Everything
          </button>
        )}
      </div>
    </div>
  );
};

export const Facts = ({
  rows,
}: {
  readonly rows: readonly (readonly [name: string, value: ReactNode])[];
}) => (
  <dl className="summary">
    {rows.map(([name, value]) => (
      <div key={name}>
        <dt>{name}</dt>
        <dd>{value}</dd>
      </div>
    ))}
  </dl>
);

/** The button, what it is doing right now, and what went wrong last time. */
export const Submit = ({
  tone,
  busy,
  step,
  error,
  children,
}: {
  /** Which side the funds land on. */
  readonly tone: "midgard" | "cardano";
  readonly busy: boolean;
  readonly step: string;
  readonly error: unknown;
  readonly children: ReactNode;
}) => (
  <>
    {error === null ? null : <Note tone="danger">{describeError(error)}</Note>}
    <button
      type="submit"
      className={`button button-${tone}`}
      disabled={busy}
      aria-busy={busy}
    >
      {busy ? `${step}…` : children}
    </button>
    <span role="status" className="sr-only">
      {busy ? step : ""}
    </span>
  </>
);

/** What a move locks on Cardano besides the amount, until it is processed. */
export const Held = ({ lovelace }: { readonly lovelace: bigint }) =>
  lovelace === 0n ? null : (
    <p className="fine">
      Your wallet also set aside <Ada lovelace={lovelace} /> to record this. It
      comes back once Midgard has processed it.
    </p>
  );

export const Sent = ({
  title,
  children,
  again,
  onAgain,
}: {
  readonly title: ReactNode;
  readonly children: ReactNode;
  readonly again: string;
  readonly onAgain: () => void;
}) => (
  <div className="sent" role="status">
    <strong className="sent-title">{title}</strong>
    {children}
    <button type="button" className="button-quiet" onClick={onAgain}>
      {again}
    </button>
  </div>
);
