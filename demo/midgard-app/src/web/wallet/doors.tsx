/**
 * The dialogs between a visitor and their funds: connect a Cardano wallet,
 * open the Midgard account, look after it. Forms ask for an open account and
 * get one back, however many steps that takes.
 */
import {
  createContext,
  type ReactNode,
  useCallback,
  useContext,
  useMemo,
  useRef,
  useState,
} from "react";

import { type Account } from "../chain/account.js";
import { useSession } from "../session.js";
import { AccountDialog } from "./account-dialog.js";
import { ConnectDialog } from "./connect-dialog.js";
import { OpenAccountDialog } from "./open-account-dialog.js";

type Door = "connect" | "open-account" | "account";

type Doors = {
  readonly connect: () => void;
  readonly showAccount: () => void;
  /** The unlocked account, or null when the visitor closed the dialog. */
  readonly openAccount: () => Promise<Account | null>;
};

const DoorsContext = createContext<Doors | null>(null);

export const useDoors = (): Doors => useContext(DoorsContext)!;

export const DoorsProvider = ({
  children,
}: {
  readonly children: ReactNode;
}) => {
  const { account } = useSession();
  const [door, setDoor] = useState<Door | null>(null);
  const waiting = useRef<((account: Account | null) => void) | null>(null);

  const leave = useCallback((opened: Account | null) => {
    setDoor(null);
    waiting.current?.(opened);
    waiting.current = null;
  }, []);

  const doors = useMemo(
    (): Doors => ({
      connect: () => setDoor("connect"),
      showAccount: () => setDoor("account"),
      openAccount: () =>
        account !== null
          ? Promise.resolve(account)
          : new Promise((resolve) => {
              waiting.current = resolve;
              setDoor("open-account");
            }),
    }),
    [account],
  );

  return (
    <DoorsContext.Provider value={doors}>
      {children}
      {door === "connect" ? (
        <ConnectDialog onClose={() => leave(null)} />
      ) : null}
      {door === "open-account" ? <OpenAccountDialog onClose={leave} /> : null}
      {door === "account" ? (
        <AccountDialog
          onClose={() => leave(null)}
          onOpenAccount={() => setDoor("open-account")}
        />
      ) : null}
    </DoorsContext.Provider>
  );
};
