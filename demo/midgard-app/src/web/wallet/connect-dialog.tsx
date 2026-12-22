import { useEffect, useState } from "react";

import { availableWallets } from "../cardano-wallet.js";
import { Icon } from "../components/icons.js";
import { Dialog, Note, useAction } from "../components/ui.js";
import { useSession } from "../session.js";
import { describeError } from "../user-error.js";

const WALLETS_TO_INSTALL = [
  ["Eternl", "https://eternl.io"],
  ["Lace", "https://www.lace.io"],
  ["Vespr", "https://vespr.xyz"],
] as const;

/** Extensions announce themselves whenever they like; look again for a while. */
const useAvailableWallets = () => {
  const [wallets, setWallets] = useState(availableWallets);
  useEffect(() => {
    const timer = setInterval(() => setWallets(availableWallets()), 700);
    return () => clearInterval(timer);
  }, []);
  return wallets;
};

export const ConnectDialog = ({
  onClose,
}: {
  readonly onClose: () => void;
}) => {
  const { connect } = useSession();
  const { busy, error, run } = useAction();
  const [chosen, setChosen] = useState<string | null>(null);
  const wallets = useAvailableWallets();
  return (
    <Dialog title="Connect a wallet" onClose={onClose}>
      {wallets.length === 0 ? (
        <>
          <p>
            No Cardano wallet was found in this browser. Install one, switch it
            to the <strong>Preprod</strong> test network, and come back.
          </p>
          <ul className="choices">
            {WALLETS_TO_INSTALL.map(([name, href]) => (
              <li key={name}>
                <a className="choice" href={href} rel="noreferrer">
                  <span>{name}</span>
                  <Icon name="out" />
                </a>
              </li>
            ))}
          </ul>
          <p className="fine">
            On a phone, open this page in your wallet app's own browser.
          </p>
        </>
      ) : (
        <>
          <p>
            Your Cardano wallet moves funds in and out and opens your Midgard
            account. Set it to the <strong>Preprod</strong> test network.
          </p>
          <ul className="choices">
            {wallets.map(({ id, name, icon }) => (
              <li key={id}>
                <button
                  type="button"
                  className="choice"
                  disabled={busy}
                  onClick={() => {
                    setChosen(id);
                    void run(async () => {
                      await connect(id);
                      onClose();
                    });
                  }}
                >
                  {icon === undefined ? (
                    <Icon name="wallet" />
                  ) : (
                    <img src={icon} alt="" width="28" height="28" />
                  )}
                  <span>{name}</span>
                  <small role="status">
                    {busy && chosen === id ? "Approve in the wallet" : ""}
                  </small>
                </button>
              </li>
            ))}
          </ul>
        </>
      )}
      {error === null ? null : (
        <Note tone="danger">{describeError(error)}</Note>
      )}
    </Dialog>
  );
};
