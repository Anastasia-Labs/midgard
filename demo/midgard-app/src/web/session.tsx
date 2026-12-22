/**
 * Who is here: the connected Cardano wallet, and the Midgard account its
 * signature opens. The account's key lives in this module's memory, and in the
 * tab's own storage only when its owner asks for that.
 */
import {
  createContext,
  type ReactNode,
  useCallback,
  useContext,
  useEffect,
  useMemo,
  useState,
} from "react";

import {
  MAX_BODY_BYTES,
  MAX_WALLET_COINS,
  type WalletCoins,
} from "../shared/api.js";
import { accountMessagePayload } from "./account-message.js";
import {
  askWallet,
  type CardanoWallet,
  connectWallet,
  isWalletEnabled,
} from "./cardano-wallet.js";
import { type Account } from "./chain/account.js";
import { config } from "./config.js";
import { loadChain } from "./load-chain.js";
import { deviceStore, tabStore } from "./storage.js";
import { UserError } from "./user-error.js";

/** The rest of a request needs far less than 64 KB. */
const MAX_COINS_LENGTH = MAX_BODY_BYTES - 64 * 1024;

const WALLET = "wallet";
const ACCOUNTS = "accounts";
const OPEN_ACCOUNT = "open-account";

export type ConnectedWallet = CardanoWallet & {
  /** Hex; the identity a Midgard account belongs to. */
  readonly stakeAddress: string;
  /** Where Cardano funds come back to. */
  readonly address: string;
};

export type Session = {
  /** True until a wallet connected on an earlier visit is back. */
  readonly restoring: boolean;
  readonly wallet: ConnectedWallet | null;
  /** This wallet's Midgard address, once it opened an account on this device. */
  readonly accountAddress: string | null;
  /** The account, while it is unlocked. */
  readonly account: Account | null;
  readonly connect: (id: string) => Promise<void>;
  readonly disconnect: () => void;
  /** Two signatures, compared: a wallet that signs differently each time
   * would open another account next time and strand this one's funds. */
  readonly createAccount: (
    keepOpen: boolean,
    onSignature: (count: 1 | 2) => void,
  ) => Promise<Account>;
  readonly unlock: (keepOpen: boolean) => Promise<Account>;
  readonly unlockWithBackup: (
    backup: string,
    keepOpen: boolean,
  ) => Promise<Account>;
  readonly lock: () => void;
  /** Stops tying this wallet to the account it opened on this device. */
  readonly forgetAccount: () => void;
};

type AccountBook = Readonly<Record<string, string | undefined>>;

const readAccounts = (): AccountBook =>
  deviceStore.read<AccountBook>(ACCOUNTS) ?? {};

const signIn = async (wallet: ConnectedWallet): Promise<Account> => {
  const chain = await loadChain();
  const signed = await askWallet(wallet.name, () =>
    wallet.api.signData(wallet.stakeAddress, accountMessagePayload(config)),
  );
  return chain.accountFromSignature(config, wallet.stakeAddress, signed);
};

const identify = async (wallet: CardanoWallet): Promise<ConnectedWallet> => {
  const [[stakeAddress], changeAddress, chain] = await Promise.all([
    askWallet(wallet.name, () => wallet.api.getRewardAddresses()),
    askWallet(wallet.name, () => wallet.api.getChangeAddress()),
    loadChain(),
  ]);
  if (stakeAddress === undefined)
    throw new UserError(
      `${wallet.name} did not give this site an account to work with. Please try another wallet.`,
    );
  return {
    ...wallet,
    stakeAddress,
    address: chain.cardanoAddress(changeAddress),
  };
};

/** What the server needs to build a Cardano transaction for this wallet. */
export const readWalletCoins = async (
  wallet: ConnectedWallet,
): Promise<WalletCoins> => {
  const [[stakeAddress], utxos, chain] = await Promise.all([
    askWallet(wallet.name, () => wallet.api.getRewardAddresses()),
    askWallet(wallet.name, () => wallet.api.getUtxos()),
    loadChain(),
  ]);
  if (stakeAddress !== wallet.stakeAddress)
    throw new UserError(
      `${wallet.name} is now on another account. Disconnect here, then connect again.`,
    );
  return {
    changeAddress: wallet.address,
    utxos: chain.largestCoins(utxos ?? [], MAX_WALLET_COINS, MAX_COINS_LENGTH),
  };
};

const SessionContext = createContext<Session | null>(null);

export const useSession = (): Session => useContext(SessionContext)!;

export const SessionProvider = ({
  children,
}: {
  readonly children: ReactNode;
}) => {
  const [restoring, setRestoring] = useState(
    () => deviceStore.read(WALLET) !== undefined,
  );
  const [wallet, setWallet] = useState<ConnectedWallet | null>(null);
  const [accounts, setAccounts] = useState(readAccounts);
  const [account, setAccount] = useState<Account | null>(null);

  const adopt = useCallback((next: ConnectedWallet) => {
    const known = readAccounts()[next.stakeAddress];
    const open = tabStore.read<Account>(OPEN_ACCOUNT);
    setWallet(next);
    setAccount(open !== undefined && open.address === known ? open : null);
    deviceStore.write(WALLET, next.id);
  }, []);

  useEffect(() => {
    const id = deviceStore.read<string>(WALLET);
    if (id === undefined) return;
    void (async () => {
      try {
        // Extensions may arrive a moment after the page.
        for (let attempt = 0; attempt < 10; attempt += 1) {
          if (await isWalletEnabled(id)) {
            adopt(await identify(await connectWallet(id)));
            return;
          }
          await new Promise((resolve) => setTimeout(resolve, 200));
        }
      } catch {
        // The visitor can connect again by hand.
      } finally {
        setRestoring(false);
      }
    })();
  }, [adopt]);

  const session = useMemo((): Session => {
    const accountAddress =
      wallet === null ? null : (accounts[wallet.stakeAddress] ?? null);
    const connected = (): ConnectedWallet => {
      if (wallet === null) throw new UserError("Connect a wallet first.");
      return wallet;
    };
    const rememberAccount = (address: string | undefined): void => {
      const book = { ...readAccounts(), [connected().stakeAddress]: address };
      deviceStore.write(ACCOUNTS, book);
      setAccounts(book);
    };
    const open = (next: Account, keepOpen: boolean): Account => {
      rememberAccount(next.address);
      tabStore.write(OPEN_ACCOUNT, keepOpen ? next : undefined);
      setAccount(next);
      return next;
    };
    const lock = () => {
      tabStore.write(OPEN_ACCOUNT, undefined);
      setAccount(null);
    };
    return {
      restoring,
      wallet,
      accountAddress,
      account,
      connect: async (id) => {
        adopt(await identify(await connectWallet(id)));
      },
      disconnect: () => {
        lock();
        deviceStore.write(WALLET, undefined);
        setWallet(null);
      },
      createAccount: async (keepOpen, onSignature) => {
        const current = connected();
        onSignature(1);
        const first = await signIn(current);
        onSignature(2);
        const second = await signIn(current);
        if (first.privateKey !== second.privateKey)
          throw new UserError(
            `${current.name} signs the same message differently each time, so it could not reopen this account later. Please use another wallet. Nothing was moved.`,
          );
        return open(first, keepOpen);
      },
      unlock: async (keepOpen) => {
        const current = connected();
        const next = await signIn(current);
        if (next.address !== accountAddress)
          throw new UserError(
            `${current.name} gave a different signature than when you opened this account, so it opens another one. Use the wallet app you started with, or your backup key.`,
          );
        return open(next, keepOpen);
      },
      unlockWithBackup: async (backup, keepOpen) =>
        open(
          (await loadChain()).accountFromBackup(backup, accountAddress),
          keepOpen,
        ),
      lock,
      forgetAccount: () => {
        lock();
        rememberAccount(undefined);
      },
    };
  }, [account, accounts, adopt, restoring, wallet]);

  return (
    <SessionContext.Provider value={session}>
      {children}
    </SessionContext.Provider>
  );
};
