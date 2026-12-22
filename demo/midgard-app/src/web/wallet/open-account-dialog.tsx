import { useState } from "react";

import { type Account } from "../chain/account.js";
import { Code, Dialog, Note, useAction } from "../components/ui.js";
import { config } from "../config.js";
import { useSession } from "../session.js";
import { describeError } from "../user-error.js";
import { BackupKey } from "./backup-key.js";

const KeepOpen = ({
  checked,
  onChange,
}: {
  readonly checked: boolean;
  readonly onChange: (checked: boolean) => void;
}) => (
  <label className="check">
    <input
      type="checkbox"
      checked={checked}
      onChange={(event) => onChange(event.target.checked)}
    />
    <span>
      Stay unlocked when I reload, until I close this tab
      <small>Leave this off on a computer you share.</small>
    </span>
  </label>
);

const UseBackup = ({
  keepOpen,
  onOpened,
}: {
  readonly keepOpen: boolean;
  readonly onOpened: (account: Account) => void;
}) => {
  const { unlockWithBackup } = useSession();
  const { busy, error, run } = useAction();
  const [backup, setBackup] = useState("");
  return (
    <details className="more">
      <summary>Use a backup key instead</summary>
      <form
        onSubmit={(event) => {
          event.preventDefault();
          void run(async () =>
            onOpened(await unlockWithBackup(backup, keepOpen)),
          );
        }}
      >
        <label className="field">
          <span>Backup key</span>
          <input
            type="password"
            autoComplete="off"
            spellCheck={false}
            placeholder="ed25519_sk1…"
            value={backup}
            onChange={(event) => setBackup(event.target.value)}
          />
        </label>
        {error === null ? null : (
          <Note tone="danger">{describeError(error)}</Note>
        )}
        <button
          type="submit"
          className="button-quiet"
          disabled={busy || backup === ""}
        >
          Open with this key
        </button>
      </form>
    </details>
  );
};

const FirstTime = ({
  onOpened,
}: {
  readonly onOpened: (a: Account) => void;
}) => {
  const { wallet, createAccount } = useSession();
  const { busy, error, run } = useAction();
  const [keepOpen, setKeepOpen] = useState(false);
  const [signature, setSignature] = useState<1 | 2>(1);
  const name = wallet?.name ?? "your wallet";
  return (
    <>
      <p>
        Midgard keeps your funds under a key of their own, so you can send
        without a wallet popup every time. {name} creates that key by signing a
        message. It moves nothing and costs nothing.
      </p>
      <ol className="steps">
        <li>
          <strong>Sign the message</strong>
          <span>It names this site: {new URL(config.origin).host}</span>
        </li>
        <li>
          <strong>Sign it once more</strong>
          <span>
            We check both signatures match, so {name} can always bring you back
            to the same account.
          </span>
        </li>
      </ol>
      <Note tone="warning">
        That signature is as good as a password. Never sign this message on any
        other website.
      </Note>
      <KeepOpen checked={keepOpen} onChange={setKeepOpen} />
      {error === null ? null : (
        <Note tone="danger">{describeError(error)}</Note>
      )}
      <button
        type="button"
        className="button button-midgard"
        disabled={busy}
        onClick={() =>
          void run(async () =>
            onOpened(await createAccount(keepOpen, setSignature)),
          )
        }
      >
        {busy
          ? `Approve signature ${signature.toString()} of 2 in ${name}`
          : "Open my account"}
      </button>
      <UseBackup keepOpen={keepOpen} onOpened={onOpened} />
    </>
  );
};

const Unlock = ({
  address,
  onOpened,
}: {
  readonly address: string;
  readonly onOpened: (account: Account) => void;
}) => {
  const { wallet, unlock, forgetAccount } = useSession();
  const { busy, error, run } = useAction();
  const [keepOpen, setKeepOpen] = useState(false);
  const name = wallet?.name ?? "your wallet";
  return (
    <>
      <p>
        Sign the same message as last time and {name} unlocks your account. It
        moves nothing and costs nothing.
      </p>
      <p className="labelled">
        Account <Code text={address} label="Your Midgard address" />
      </p>
      <KeepOpen checked={keepOpen} onChange={setKeepOpen} />
      {error === null ? null : (
        <Note tone="danger">
          <p>{describeError(error)}</p>
        </Note>
      )}
      <button
        type="button"
        className="button button-midgard"
        disabled={busy}
        onClick={() => void run(async () => onOpened(await unlock(keepOpen)))}
      >
        {busy ? `Approve the signature in ${name}` : "Unlock"}
      </button>
      <UseBackup keepOpen={keepOpen} onOpened={onOpened} />
      <details className="more">
        <summary>This is not my account</summary>
        <p>
          This device remembers one Midgard account for {name}. Forget it to
          open the one {name} signs for. No funds move, and a backup key opens
          the old one again.
        </p>
        <button type="button" className="button-quiet" onClick={forgetAccount}>
          Forget this account here
        </button>
      </details>
    </>
  );
};

const Opened = ({
  account,
  onDone,
}: {
  readonly account: Account;
  readonly onDone: () => void;
}) => (
  <>
    <p>
      This is where you hold funds on Midgard. Share the address to be paid
      there.
    </p>
    <p className="labelled">
      <Code text={account.address} label="Your Midgard address" full copy />
    </p>
    <BackupKey account={account} />
    <button type="button" className="button button-midgard" onClick={onDone}>
      Continue
    </button>
  </>
);

export const OpenAccountDialog = ({
  onClose,
}: {
  readonly onClose: (account: Account | null) => void;
}) => {
  const { accountAddress } = useSession();
  const [created, setCreated] = useState<Account | null>(null);
  if (created !== null)
    return (
      <Dialog title="Your account is open" onClose={() => onClose(created)}>
        <Opened account={created} onDone={() => onClose(created)} />
      </Dialog>
    );
  return accountAddress === null ? (
    <Dialog title="Open your Midgard account" onClose={() => onClose(null)}>
      <FirstTime onOpened={setCreated} />
    </Dialog>
  ) : (
    <Dialog title="Unlock your account" onClose={() => onClose(null)}>
      <Unlock address={accountAddress} onOpened={onClose} />
    </Dialog>
  );
};
