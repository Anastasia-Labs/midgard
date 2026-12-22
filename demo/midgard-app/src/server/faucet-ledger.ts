/**
 * The faucet's limits: one payment per account and per client in any 24 hours,
 * and a total for everyone. Every payment is on disk before the money moves,
 * so a restart cannot reopen a limit.
 */
import { readFile } from "node:fs/promises";

import { writeTextFileAtomic } from "@al-ft/midgard-core/atomic-write";
import { httpAddressBytes } from "@al-ft/midgard-core/http-address";
import { getAddressDetails } from "@lucid-evolution/lucid";

import { Refusal } from "./refusal.js";

const WINDOW_MS = 24 * 60 * 60_000;

type Payment = {
  readonly at: number;
  readonly account: string;
  readonly client: string;
  readonly lovelace: string;
};

export type FaucetReservation = {
  /** Gives the limits back, for a payment that certainly was not made. */
  readonly release: () => Promise<void>;
};

export type FaucetLedger = {
  readonly reserve: (
    address: string,
    clientIp: string,
  ) => Promise<FaucetReservation>;
};

/** One wallet has many addresses, but they share a stake key. */
const accountOf = (address: string): string => {
  const { stakeCredential, paymentCredential } = getAddressDetails(address);
  return (stakeCredential ?? paymentCredential)!.hash;
};

/** A home network holds a whole IPv6 /64, so that is one client. */
const clientOf = (ip: string): string => {
  const bytes = Buffer.from(httpAddressBytes(ip));
  return (bytes.length === 16 ? bytes.subarray(0, 8) : bytes).toString("hex");
};

const readPayments = async (file: string): Promise<readonly Payment[]> => {
  let text: string;
  try {
    text = await readFile(file, "utf8");
  } catch (cause) {
    if ((cause as NodeJS.ErrnoException).code === "ENOENT") return [];
    throw cause;
  }
  return (JSON.parse(text) as { readonly payments: readonly Payment[] })
    .payments;
};

export const openFaucetLedger = async ({
  file,
  dripLovelace,
  dailyLovelace,
  now = Date.now,
}: {
  readonly file: string;
  readonly dripLovelace: bigint;
  readonly dailyLovelace: bigint;
  readonly now?: () => number;
}): Promise<FaucetLedger> => {
  let payments = await readPayments(file);
  let writes = Promise.resolve();
  const save = (next: readonly Payment[]): Promise<void> => {
    payments = next;
    const contents = `${JSON.stringify({ payments })}\n`;
    writes = writes
      .catch(() => undefined)
      .then(() => writeTextFileAtomic(file, contents, { mode: 0o600 }));
    return writes;
  };
  /** Refuses until the oldest of `matching` leaves the window. */
  const refuseUntilFree = (matching: readonly Payment[], message: string) => {
    if (matching.length === 0) return;
    const oldest = Math.min(...matching.map(({ at }) => at));
    throw new Refusal(429, message, oldest + WINDOW_MS - now());
  };

  return {
    reserve: async (address, clientIp) => {
      const at = now();
      const recent = payments.filter((payment) => payment.at > at - WINDOW_MS);
      const account = accountOf(address);
      const client = clientOf(clientIp);
      refuseUntilFree(
        recent.filter((payment) => payment.account === account),
        "This wallet already received test ADA today.",
      );
      refuseUntilFree(
        recent.filter((payment) => payment.client === client),
        "Someone on your network already received test ADA today.",
      );
      const paid = recent.reduce(
        (total, payment) => total + BigInt(payment.lovelace),
        0n,
      );
      if (paid + dripLovelace > dailyLovelace)
        refuseUntilFree(
          recent,
          "The faucet has given out all of today's test ADA.",
        );
      const payment = {
        at,
        account,
        client,
        lovelace: dripLovelace.toString(),
      };
      await save([...recent, payment]);
      return {
        release: () => save(payments.filter((entry) => entry !== payment)),
      };
    },
  };
};
