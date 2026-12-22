/** Cardano wallets in this browser, through the CIP-30 bridge they install. */
import { UserError } from "./user-error.js";

type WalletApi = {
  readonly getNetworkId: () => Promise<number>;
  readonly getUtxos: () => Promise<readonly string[] | null | undefined>;
  readonly getBalance: () => Promise<string>;
  readonly getChangeAddress: () => Promise<string>;
  readonly getRewardAddresses: () => Promise<readonly string[]>;
  readonly signTx: (tx: string, partialSign?: boolean) => Promise<string>;
  readonly signData: (
    address: string,
    payload: string,
  ) => Promise<{ readonly signature: string; readonly key: string }>;
};

type InjectedWallet = {
  readonly name?: unknown;
  readonly icon?: unknown;
  readonly isEnabled: () => Promise<boolean>;
  readonly enable: () => Promise<WalletApi>;
};

export type WalletOption = {
  readonly id: string;
  readonly name: string;
  /** A data URI, or undefined when the wallet gives anything else. */
  readonly icon: string | undefined;
};

export type CardanoWallet = WalletOption & { readonly api: WalletApi };

const injected = (): Readonly<Record<string, unknown>> =>
  (window as { readonly cardano?: Readonly<Record<string, unknown>> })
    .cardano ?? {};

const isWallet = (entry: unknown): entry is InjectedWallet =>
  typeof entry === "object" &&
  entry !== null &&
  typeof (entry as Partial<InjectedWallet>).enable === "function" &&
  typeof (entry as Partial<InjectedWallet>).isEnabled === "function";

const describe = (id: string, wallet: InjectedWallet): WalletOption => ({
  id,
  name: typeof wallet.name === "string" ? wallet.name.slice(0, 40) : id,
  icon:
    typeof wallet.icon === "string" && wallet.icon.startsWith("data:image/")
      ? wallet.icon
      : undefined,
});

export const availableWallets = (): readonly WalletOption[] => {
  const seen = new Set<string>();
  return Object.entries(injected()).flatMap(([id, entry]) => {
    if (!isWallet(entry)) return [];
    const option = describe(id, entry);
    // Some wallets install themselves under two names.
    if (seen.has(option.name)) return [];
    seen.add(option.name);
    return [option];
  });
};

/** CIP-30's codes for a person saying no: refused access, or a signature. */
const isDeclined = (cause: unknown): boolean => {
  const { code, info } = (cause ?? {}) as {
    readonly code?: unknown;
    readonly info?: unknown;
  };
  return (
    code === -3 ||
    code === 2 ||
    code === 3 ||
    /declin|reject|cancel|refus/iu.test(
      typeof info === "string" ? info : String(cause),
    )
  );
};

/** Runs one wallet call and says what went wrong in plain words. */
export const askWallet = async <T>(
  name: string,
  ask: () => Promise<T>,
): Promise<T> => {
  try {
    return await ask();
  } catch (cause) {
    throw new UserError(
      isDeclined(cause)
        ? `You declined the request in ${name}. Nothing was signed or sent.`
        : `${name} could not do that. Open the wallet, check it is unlocked and on the Preprod network, then try again.`,
    );
  }
};

export const isWalletEnabled = async (id: string): Promise<boolean> => {
  const entry = injected()[id];
  return isWallet(entry) && (await entry.isEnabled().catch(() => false));
};

export const connectWallet = async (id: string): Promise<CardanoWallet> => {
  const entry = injected()[id];
  if (!isWallet(entry))
    throw new UserError("That wallet is not installed in this browser.");
  const option = describe(id, entry);
  const api = await askWallet(option.name, () => entry.enable());
  if ((await askWallet(option.name, () => api.getNetworkId())) !== 0)
    throw new UserError(
      `${option.name} is on Cardano's main network. Midgard runs on the Preprod test network: switch it in the wallet's settings, then connect again.`,
    );
  return { ...option, api };
};
