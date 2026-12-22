/** The small parts every page is made of. */
import { type ReactNode, useEffect, useId, useRef, useState } from "react";
import { Link } from "wouter";

import {
  formatAda,
  formatAgo,
  formatDuration,
  formatTime,
  shorten,
} from "../format.js";
import { type HeadLevel, type Timing } from "../node-api.js";
import { useNow, useTiming } from "../queries.js";
import { describeError } from "../user-error.js";
import { Icon } from "./icons.js";

export const Ada = ({
  lovelace,
  className = "",
}: {
  readonly lovelace: bigint;
  readonly className?: string;
}) => {
  const [whole, fraction] = formatAda(lovelace).split(".");
  return (
    <span className={`ada ${className}`}>
      {whole}
      {fraction === undefined ? null : (
        <span className="ada-fraction">.{fraction}</span>
      )}
      <span className="ada-unit"> ADA</span>
    </span>
  );
};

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
        <Link href={href} title={text}>
          {body}
        </Link>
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
  const timing = useTiming();
  return timing === undefined ? (
    <span aria-label="a while">…</span>
  ) : (
    formatDuration(timing[name])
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

export const Note = ({
  tone = "plain",
  title,
  children,
}: {
  readonly tone?: "plain" | "warning" | "danger" | "good";
  readonly title?: string;
  readonly children?: ReactNode;
}) => (
  <div
    className={`note note-${tone}`}
    role={tone === "danger" ? "alert" : undefined}
  >
    {title === undefined ? null : <strong>{title}</strong>}
    {children}
  </div>
);

export const LoadError = ({
  error,
  retry,
}: {
  readonly error: unknown;
  readonly retry: () => unknown;
}) => (
  <Note tone="danger">
    <p>{describeError(error)}</p>
    <button type="button" className="button-quiet" onClick={() => void retry()}>
      Try again
    </button>
  </Note>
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
  const heading = useRef<HTMLHeadingElement>(null);
  useEffect(() => {
    document.title = `${title} · Midgard`;
  }, [title]);
  return (
    <header className="page-title">
      <h1 ref={heading} tabIndex={-1}>
        {title}
      </h1>
      {children}
    </header>
  );
};

/** The browser's own modal dialog: it traps focus and closes on Escape. */
export const Dialog = ({
  title,
  onClose,
  children,
}: {
  readonly title: string;
  readonly onClose: () => void;
  readonly children: ReactNode;
}) => {
  const dialog = useRef<HTMLDialogElement>(null);
  const titleId = useId();
  useEffect(() => {
    dialog.current?.showModal();
  }, []);
  return (
    <dialog
      ref={dialog}
      aria-labelledby={titleId}
      onClose={onClose}
      onClick={(event) => {
        if (event.target === dialog.current) dialog.current.close();
      }}
    >
      <div className="dialog-body">
        <div className="dialog-head">
          <h2 id={titleId}>{title}</h2>
          <button
            type="button"
            className="icon-button"
            aria-label="Close"
            onClick={() => dialog.current?.close()}
          >
            <Icon name="cross" />
          </button>
        </div>
        {children}
      </div>
    </dialog>
  );
};

/** Runs one action at a time and keeps what it said when it failed. */
export const useAction = () => {
  const [error, setError] = useState<unknown>(null);
  const [busy, setBusy] = useState(false);
  const run = async (action: () => Promise<void>): Promise<void> => {
    setError(null);
    setBusy(true);
    try {
      await action();
    } catch (cause) {
      console.error(cause);
      setError(cause);
    } finally {
      setBusy(false);
    }
  };
  return { busy, error, run, clear: () => setError(null) };
};
