import { useId, useState } from "react";
import { useLocation } from "wouter";

import { nodeApi } from "../queries.js";
import { UserError } from "../user-error.js";
import { describeError } from "../user-error.js";
import { Icon } from "./icons.js";
import { useAction } from "./ui.js";

/** Where the page for a hash or address is, whatever kind it is. */
export const findPage = async (text: string): Promise<string> => {
  const typed = text.trim().toLowerCase().replace(/^0x/u, "");
  if (/^addr(?:_test)?1[a-z0-9]{20,}$/u.test(typed)) return `/address/${typed}`;
  if (/^[0-9a-f]{56}$/u.test(typed)) return `/block/${typed}`;
  const txHash = /^([0-9a-f]{64})(?:#\d+)?$/u.exec(typed)?.[1];
  if (txHash === undefined)
    throw new UserError(
      "Enter a whole transaction hash, block hash or address.",
    );
  if ((await nodeApi.transaction(txHash)) !== undefined) return `/tx/${txHash}`;
  // A Cardano transaction that moved funds in or out leads to its status.
  const [deposit, withdrawal] = await Promise.all([
    nodeApi.deposit({ cardanoTxHash: txHash }),
    nodeApi.withdrawal({ cardanoTxHash: txHash }),
  ]);
  if (deposit !== undefined || withdrawal !== undefined)
    return `/move/${txHash}`;
  throw new UserError("Nothing on Midgard has that hash.");
};

export const Search = () => {
  const id = useId();
  const [, navigate] = useLocation();
  const [text, setText] = useState("");
  const { busy, error, run, clear } = useAction();
  return (
    <form
      className="search"
      role="search"
      onSubmit={(event) => {
        event.preventDefault();
        void run(async () => {
          navigate(await findPage(text));
          setText("");
        });
      }}
    >
      <label htmlFor={id} className="sr-only">
        Search by transaction, block or address
      </label>
      <div className="search-box">
        <Icon name="search" />
        <input
          id={id}
          type="search"
          autoComplete="off"
          spellCheck={false}
          placeholder="Any hash or address"
          value={text}
          onChange={(event) => {
            setText(event.target.value);
            clear();
          }}
        />
        <button type="submit" disabled={busy || text.trim() === ""}>
          {busy ? "Looking" : "Search"}
        </button>
      </div>
      {error === null ? null : (
        <p className="search-error" role="alert">
          {describeError(error)}
        </p>
      )}
    </form>
  );
};
