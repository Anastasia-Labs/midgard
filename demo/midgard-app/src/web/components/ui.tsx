/** The small parts every page is made of. */
import { type ReactNode, useEffect, useState } from "react";

import { formatAgo, formatDuration, formatTime, shorten } from "../format.js";
import { type HeadLevel, type Timing } from "../node-api.js";
import { useNow, useProtocol } from "../queries.js";
import { describeError } from "../user-error.js";
import { Icon } from "./icons.js";

export const CopyButton = ({
  text,
  label,
}: {
  readonly text: string;
  readonly label: string;
}) => {
  const [copied, setCopied] = useState(false);
  useEffect(() => {
    if (!copied) return;
    const timer = setTimeout(() => setCopied(false), 1_600);
    return () => clearTimeout(timer);
  }, [copied]);
  return (
    <button
      type="button"
      className="icon-button"
      aria-label={copied ? "Copied" : `Copy ${label}`}
      title={copied ? "Copied" : `Copy ${label}`}
      onClick={() => {
        void navigator.clipboard.writeText(text).then(
          () => setCopied(true),
          () => undefined,
        );
      }}
    >
      <Icon name={copied ? "check" : "copy"} />
    </button>
  );
};

/** A hash or address: short on screen, whole for copying and screen readers. */
export const Code = ({
  text,
  label,
  href,
  full = false,
  copy = false,
}: {
  readonly text: string;
  readonly label: string;
  readonly href?: string;
  readonly full?: boolean;
  readonly copy?: boolean;
}) => {
  const shown = full ? text : shorten(text, text.startsWith("addr") ? 14 : 8);
  const body = (
    <>
      <span aria-hidden="true">{shown}</span>
      <span className="sr-only">{`${label} ${text}`}</span>
    </>
  );
  return (
    <span className={full ? "code code-full" : "code"}>
      {href === undefined ? (
        <span title={text}>{body}</span>
      ) : (
        <a href={href} title={text}>
          {body}
        </a>
      )}
      {copy ? <CopyButton text={text} label={label} /> : null}
    </span>
  );
};

export const TimeAgo = ({ time }: { readonly time: number }) => (
  <time dateTime={new Date(time).toISOString()} title={formatTime(time)}>
    {formatAgo(time, useNow())}
  </time>
);

/** One of the deployment's waits, once the node has said how long it is. */
export const Wait = ({ for: name }: { readonly for: keyof Timing }) => {
  const timing = useProtocol()?.timing;
  return timing === undefined ? (
    <span aria-label="a while">…</span>
  ) : (
    formatDuration(timing[name])
  );
};

/** A plain send, one coin in and two out, is this many bytes. */
const SEND_BYTES = 357;

/** What a plain send costs, once the node has said its rates. */
export const SendFee = () => {
  const fee = useProtocol()?.protocolFeeParameters;
  return fee === undefined ? (
    <span aria-label="little">…</span>
  ) : (
    `${((Number(fee.minFeeA) * SEND_BYTES + Number(fee.minFeeB)) / 1_000_000).toFixed(3)} ADA`
  );
};

export const LEVELS: Readonly<
  Record<HeadLevel, { readonly name: string; readonly meaning: string }>
> = {
  soft: { name: "Accepted", meaning: "In Midgard, not yet on Cardano" },
  landed: { name: "Written to Cardano", meaning: "Recorded on Cardano" },
  safe: {
    name: "Confirmed",
    meaning: "Deep enough in Cardano that it will stay",
  },
  merged: { name: "Final", meaning: "The safety wait is over" },
  final: { name: "Final", meaning: "The safety wait is over" },
};

export const Level = ({ level }: { readonly level: HeadLevel }) => (
  <span className={`level level-${level}`} title={LEVELS[level].meaning}>
    {LEVELS[level].name}
  </span>
);

export const Skeleton = ({ lines = 3 }: { readonly lines?: number }) => (
  <div className="skeleton" role="status">
    <span className="sr-only">Loading</span>
    {Array.from({ length: lines }, (_, index) => (
      <span key={index} className="skeleton-line" />
    ))}
  </div>
);

export const LoadError = ({
  error,
  retry,
}: {
  readonly error: unknown;
  readonly retry: () => unknown;
}) => (
  <div className="note" role="alert">
    <p>{describeError(error)}</p>
    <button type="button" className="button-quiet" onClick={() => void retry()}>
      Try again
    </button>
  </div>
);

export const Empty = ({
  title,
  children,
}: {
  readonly title: string;
  readonly children?: ReactNode;
}) => (
  <div className="empty">
    <strong>{title}</strong>
    {children}
  </div>
);

export const PageTitle = ({
  title,
  children,
}: {
  readonly title: string;
  readonly children?: ReactNode;
}) => {
  useEffect(() => {
    document.title = `${title} · Midgard`;
  }, [title]);
  return (
    <header className="page-title">
      <h1>{title}</h1>
      {children}
    </header>
  );
};
