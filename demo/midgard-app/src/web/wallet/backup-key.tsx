import { useState } from "react";

import { type Account } from "../chain/account.js";
import { CopyButton } from "../components/ui.js";

const download = (account: Account): void => {
  const text = [
    "Midgard backup key (Preprod test network)",
    `Account: ${account.address}`,
    `Key: ${account.privateKey}`,
    "",
    "Whoever has this key can take everything the account holds.",
    "",
  ].join("\n");
  const url = URL.createObjectURL(new Blob([text], { type: "text/plain" }));
  const link = document.createElement("a");
  link.href = url;
  link.download = "midgard-backup-key.txt";
  link.click();
  URL.revokeObjectURL(url);
};

export const BackupKey = ({ account }: { readonly account: Account }) => {
  const [shown, setShown] = useState(false);
  return (
    <section className="backup">
      <h3>Backup key</h3>
      <p>
        Your wallet can always reopen this account. The backup key opens it if
        you lose the wallet, or change to another wallet app. Keep it like a
        password: whoever has it can take your Midgard funds.
      </p>
      {shown ? (
        <p className="secret">
          <code>{account.privateKey}</code>
          <CopyButton text={account.privateKey} label="backup key" />
        </p>
      ) : null}
      <div className="row">
        <button
          type="button"
          className="button-quiet"
          onClick={() => setShown(!shown)}
        >
          {shown ? "Hide key" : "Show key"}
        </button>
        <button
          type="button"
          className="button-quiet"
          onClick={() => download(account)}
        >
          Save to a file
        </button>
      </div>
    </section>
  );
};
