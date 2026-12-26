import { promisify } from "node:util";
import { zstdCompress } from "node:zlib";

import { encodeMidgardProofSubmission } from "@al-ft/midgard-core/cek-proof";
import { assetsToValue, CML, walletFromSeed } from "@lucid-evolution/lucid";

import type { NodeUtxo } from "../../src/commands/command-utils.js";
import { V1_SUBMISSION_MEDIA_TYPE } from "../../src/commands/http/submission-capacity.js";
import { buildTransferTxWithMinFee } from "../../src/commands/transfer-build-core.js";
import {
  createL2PeerLibp2pClient,
  type L2PeerLibp2pClient,
} from "../../src/l2-peer/libp2p-transport.js";
import {
  decodePeerResponse,
  encodePeerList,
  encodeSignedPeerRequest,
  l2PeerInventoryProtocolId,
  l2PeerTxsProtocolId,
  PEER_ENCODING_IDENTITY,
  PEER_ENCODING_ZSTD,
  type PeerResponseEnvelope,
} from "../../src/l2-peer/protocol.js";
import type { NodeConfigDep } from "../../src/services/index.js";
import {
  makeMidgardTxOutput,
  makeOutRefCbor,
} from "../midgard-output-helpers.js";

const zstdCompressAsync = promisify(zstdCompress);

/** The hub-oracle policy id of the deployment these nodes belong to. */
export const PEER_TEST_DEPLOYMENT = "5e".repeat(28);
export const PEER_TEST_TXS_PROTOCOL = l2PeerTxsProtocolId(PEER_TEST_DEPLOYMENT);
export const PEER_TEST_INVENTORY_PROTOCOL =
  l2PeerInventoryProtocolId(PEER_TEST_DEPLOYMENT);

/** An operator: its seed phrase, signing key and key hash. */
export const operatorFromSeed = (seedPhrase: string) => {
  const wallet = walletFromSeed(seedPhrase, { network: "Preprod" });
  const privateKey = CML.PrivateKey.from_bech32(wallet.paymentKey);
  const publicKey = privateKey.to_public();
  return {
    seedPhrase,
    address: wallet.address,
    paymentKey: wallet.paymentKey,
    keyHash: publicKey.hash().to_hex(),
    signer: {
      verificationKeyHex: Buffer.from(publicKey.to_raw_bytes()).toString("hex"),
      sign: (message: Uint8Array) => privateKey.sign(message).to_hex(),
    },
  };
};
export type TestOperator = ReturnType<typeof operatorFromSeed>;

/** One spendable L2 output of `owner`, as a node ledger holds it. */
export const l2Output = (
  owner: TestOperator | { readonly address: string },
  txHashByte: number,
  lovelace: bigint,
) => {
  const txHash = txHashByte.toString(16).padStart(2, "0").repeat(32);
  const outputCbor = Buffer.from(
    makeMidgardTxOutput(
      CML.Address.from_bech32(owner.address),
      assetsToValue({ lovelace }),
    ).to_cbor_bytes(),
  );
  return {
    txHash,
    outputIndex: 0,
    outrefCbor: makeOutRefCbor(txHash, 0),
    outputCbor,
    address: owner.address,
    assets: { lovelace },
  };
};
export type L2Output = NodeUtxo;

/** A signed self-transfer of `lovelace` by `owner`, spending `inputs`. */
export const buildTransfer = (
  owner: TestOperator,
  inputs: readonly L2Output[],
  lovelace: bigint,
  config: Pick<NodeConfigDep, "MIN_FEE_A" | "MIN_FEE_B">,
) =>
  buildTransferTxWithMinFee({
    senderAddress: owner.address,
    destinationAddress: owner.address,
    signer: CML.PrivateKey.from_bech32(owner.paymentKey),
    availableUtxos: inputs,
    requestedAssets: { lovelace },
    network: "Preprod",
    networkId: 0n,
    minFeeA: config.MIN_FEE_A,
    minFeeB: config.MIN_FEE_B,
  });

export type PostReply = {
  readonly status: number;
  readonly headers: Headers;
  readonly body: Buffer;
};

/** Posts `body` to `url`, as an HTTP client does. */
export const post = async (
  url: string,
  body: Uint8Array,
  headers: Record<string, string>,
): Promise<PostReply> => {
  const response = await fetch(url, { method: "POST", headers, body });
  return {
    status: response.status,
    headers: response.headers,
    body: Buffer.from(await response.arrayBuffer()),
  };
};

let sharedTestClient: Promise<L2PeerLibp2pClient> | undefined;
const getSharedTestClient = (): Promise<L2PeerLibp2pClient> => {
  sharedTestClient ??= createL2PeerLibp2pClient();
  return sharedTestClient;
};

/** Sends a raw libp2p peer request frame to `peerMultiaddr` on `protocolId`. */
export const peerRawRequest = async (
  peerMultiaddr: string,
  protocolId: string,
  rawFrame: Uint8Array,
  timeoutMs = 15_000,
): Promise<PeerResponseEnvelope> => {
  const client = await getSharedTestClient();
  const replyBytes = await client.request(
    peerMultiaddr,
    protocolId,
    rawFrame,
    timeoutMs,
  );
  return decodePeerResponse(replyBytes);
};

/** Sends a signed libp2p peer request carrying `items` to `peerMultiaddr`. */
export const signedPeerRequest = async (
  peerMultiaddr: string,
  protocolId: string,
  items: readonly Uint8Array[],
  signer: TestOperator["signer"],
  { deployment = PEER_TEST_DEPLOYMENT, zstd = false } = {} as {
    readonly deployment?: string;
    readonly zstd?: boolean;
  },
): Promise<PeerResponseEnvelope> => {
  const rawBody = encodePeerList(items);
  const body = zstd ? await zstdCompressAsync(rawBody) : rawBody;
  const frame = encodeSignedPeerRequest(
    signer,
    protocolId,
    deployment,
    body,
    zstd ? PEER_ENCODING_ZSTD : PEER_ENCODING_IDENTITY,
  );
  return peerRawRequest(peerMultiaddr, protocolId, frame);
};

/** Submits a transaction to `/submit` as a user does. */
export const submitTx = (
  baseUrl: string,
  txCbor: Uint8Array,
  headers: Record<string, string> = {},
) =>
  post(
    `${baseUrl}/submit`,
    encodeMidgardProofSubmission({ transactionCbor: Buffer.from(txCbor) }),
    { "content-type": V1_SUBMISSION_MEDIA_TYPE, ...headers },
  );
