import {
  encodeMidgardAddressText,
  encodeMidgardSpendInputItem,
} from "@al-ft/midgard-core/codec";
import { NAMED_NETWORK_L1_SLOT_CONFIGS } from "@al-ft/midgard-core/l1-slot-config";
import type {
  ReplicaCanonicalChainState,
  ReplicaChainSource,
} from "@al-ft/midgard-replica";
import {
  ALICE_ADDR_BYTES,
  type BuiltTestBlock,
} from "@al-ft/midgard-replica/tests/test-block-builder";
import { CML } from "@lucid-evolution/lucid";

export const BOB_KEY = CML.PrivateKey.from_normal_bytes(Buffer.alloc(32, 0x43));

export const BOB_ADDR_BYTES = Buffer.from(
  CML.EnterpriseAddress.new(
    0,
    CML.Credential.new_pub_key(BOB_KEY.to_public().hash()),
  )
    .to_address()
    .to_raw_bytes(),
);
export const ALICE_ADDR = encodeMidgardAddressText(ALICE_ADDR_BYTES);
export const BOB_ADDR = encodeMidgardAddressText(BOB_ADDR_BYTES);

export const HUB_ORACLE_POLICY_ID = "aa".repeat(28);

export const makeOutRef = (txHashHex: string, outputIndex = 0): Buffer =>
  encodeMidgardSpendInputItem({
    txId: Buffer.from(txHashHex, "hex"),
    outputIndex,
  });

/** The Cardano transaction the test chain says committed a block. */
export const commitTxHashOf = (headerHash: string): string =>
  headerHash.padEnd(64, "0");

export class MutableTestChainSource {
  private currentEpoch = 1;
  private canonical: ReplicaCanonicalChainState | undefined;
  private readonly blocks = new Map<string, BuiltTestBlock>();

  addBlock(block: BuiltTestBlock): void {
    this.blocks.set(block.headerHash, block);
  }

  setCanonical(
    state: ReplicaCanonicalChainState | undefined,
    bumpEpoch = false,
  ): void {
    if (bumpEpoch) this.currentEpoch += 1;
    this.canonical = state;
  }

  source(): ReplicaChainSource {
    return {
      epoch: () => this.currentEpoch,
      readCanonicalState: async () => this.canonical,
      protocolFees: async () => ({ minFeeA: 0n, minFeeB: 0n }),
      headerAt: async (hash) => this.blocks.get(hash)?.header,
      payloadAt: async (hash) => this.blocks.get(hash)?.payloadEnvelopeCbor,
      materialFor: async ({ headerHash }) => {
        const block = this.blocks.get(headerHash);
        if (block === undefined) {
          throw new Error(`missing material for ${headerHash}`);
        }
        return { ...block.material, commitTxHash: commitTxHashOf(headerHash) };
      },
      l1SlotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
    };
  }
}
