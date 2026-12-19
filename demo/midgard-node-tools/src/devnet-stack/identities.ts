import { randomBytes } from "node:crypto";

import { governedThresholdFloor } from "@al-ft/midgard-sdk/da";
import { CML, walletFromSeed } from "@lucid-evolution/lucid";
import { generateMnemonic } from "bip39";

import { createOnce } from "./durable.js";
import type { Layout } from "./layout.js";

/**
 * One distinct funded wallet per actor. Sharing a wallet between two actors
 * that build transactions independently makes them race for the same UTxOs,
 * so every submitting process gets its own.
 */
export const WALLET_ROLES = [
  "operator",
  "merge",
  "referenceScript",
  "settlement",
  "daCosigner",
  "daAvailability0",
  "daAvailability1",
  "watcherProver",
  "watcherAvailability",
  "userA",
  "userB",
  "userC",
] as const;
export type CommitteeSize = 2 | 7;
export type WalletRole =
  | (typeof WALLET_ROLES)[number]
  | `daAvailability${number}`;
export const walletRoles = (size: CommitteeSize): readonly WalletRole[] => [
  ...WALLET_ROLES,
  ...Array.from(
    { length: size - 2 },
    (_, i) => `daAvailability${i + 2}` as const,
  ),
];
export const USER_ROLES = ["userA", "userB", "userC"] as const;
export type UserRole = (typeof USER_ROLES)[number];

export const LIBP2P_IDENTITIES = [
  "producer",
  "committee0",
  "committee1",
  "retained",
] as const;

type Libp2pRole = (typeof LIBP2P_IDENTITIES)[number] | `committee${number}`;
const libp2pRoles = (size: CommitteeSize): readonly Libp2pRole[] => [
  ...LIBP2P_IDENTITIES,
  ...Array.from({ length: size - 2 }, (_, i) => `committee${i + 2}` as const),
];

export type Identities = {
  readonly schemaVersion: "midgard-devnet-identities-v1";
  readonly seeds: Record<WalletRole, string>;
  /** 32-byte hex seeds for `seed:` libp2p key sources. */
  readonly libp2p: Record<Libp2pRole, string>;
  /** Dedicated signers alongside the bond-paying cosigner in a seven-seat run. */
  readonly daSigners?: readonly string[];
  readonly adminApiKey: string;
  readonly publicReaderPassword: string;
};

const hex32 = () => randomBytes(32).toString("hex");

const record = <K extends string, V>(keys: readonly K[], make: () => V) =>
  Object.fromEntries(keys.map((key) => [key, make()])) as Record<K, V>;

export const committeeSize = (identities: Identities): CommitteeSize =>
  identities.daSigners === undefined &&
  identities.libp2p?.committee2 === undefined
    ? 2
    : 7;

export const committeeThreshold = (identities: Identities) =>
  governedThresholdFloor(committeeSize(identities));

export const requireCompleteIdentities = (
  identities: Identities | undefined,
  requested?: CommitteeSize,
): Identities => {
  const incomplete =
    "existing deployment identities are incomplete; recovery never generates replacements";
  if (!identities) throw new Error(incomplete);
  const size = committeeSize(identities);
  const nonempty = (value: unknown) =>
    typeof value === "string" && value.length > 0;
  if (
    identities.schemaVersion !== "midgard-devnet-identities-v1" ||
    !walletRoles(size).every((role) => nonempty(identities.seeds?.[role])) ||
    !libp2pRoles(size).every((role) => nonempty(identities.libp2p?.[role])) ||
    (size === 7 &&
      (!Array.isArray(identities.daSigners) ||
        identities.daSigners.length !== size - 1 ||
        !identities.daSigners.every(nonempty))) ||
    !nonempty(identities.adminApiKey) ||
    !nonempty(identities.publicReaderPassword)
  )
    throw new Error(incomplete);
  if (requested !== undefined && requested !== size)
    throw new Error(
      `this run's committee size is fixed at ${size}; use a new --run-dir to change it`,
    );
  return identities;
};

export const loadIdentities = (
  layout: Layout,
  requested?: CommitteeSize,
): Identities => {
  const size = requested ?? 2;
  const seed = () => generateMnemonic(256);
  const identities = createOnce<Identities>(layout.identities, () => ({
    schemaVersion: "midgard-devnet-identities-v1",
    seeds: record(walletRoles(size), seed),
    libp2p: record(libp2pRoles(size), hex32),
    ...(size === 7
      ? { daSigners: Array.from({ length: size - 1 }, seed) }
      : {}),
    adminApiKey: hex32(),
    publicReaderPassword: hex32(),
  }));
  return requireCompleteIdentities(identities, requested);
};

export type WalletInfo = {
  readonly address: string;
  /** Raw Ed25519 payment verification key, hex. */
  readonly paymentVkey: string;
  readonly paymentKeyHash: string;
};

/**
 * The roles `mg-challenger` signs as. It holds each of its wallets at the
 * key's Enterprise address, so the run funds and reads them there.
 */
const WATCHER_WALLET_ROLES: ReadonlySet<WalletRole> = new Set([
  "watcherProver",
  "watcherAvailability",
]);

export const walletInfo = (
  seed: string,
  addressType: "Base" | "Enterprise" = "Base",
): WalletInfo => {
  const wallet = walletFromSeed(seed, { network: "Custom", addressType });
  const key = CML.PrivateKey.from_bech32(wallet.paymentKey);
  const vkey = key.to_public();
  return {
    address: wallet.address,
    paymentVkey: Buffer.from(vkey.to_raw_bytes()).toString("hex"),
    paymentKeyHash: vkey.hash().to_hex(),
  };
};

export const walletInfos = (identities: Identities) =>
  Object.fromEntries(
    walletRoles(committeeSize(identities)).map((role) => [
      role,
      walletInfo(
        identities.seeds[role]!,
        WATCHER_WALLET_ROLES.has(role) ? "Enterprise" : "Base",
      ),
    ]),
  ) as Record<WalletRole, WalletInfo>;

/** Match the verification-key ordering used by initialization and the DA governor. */
export const committeeMembers = (identities: Identities) =>
  [
    identities.seeds.daCosigner,
    ...(identities.daSigners ?? [identities.seeds.operator]),
  ]
    .map((seed) => ({ seed, vkey: walletInfo(seed).paymentVkey }))
    .sort((a, b) => (a.vkey < b.vkey ? -1 : a.vkey > b.vkey ? 1 : 0))
    .map((member, index) => ({
      ...member,
      index,
      availabilitySeed: identities.seeds[`daAvailability${index}`]!,
      libp2pSeed: identities.libp2p[`committee${index}`]!,
    }));
