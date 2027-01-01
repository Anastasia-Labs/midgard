import { encodeCbor } from "@al-ft/midgard-core";

/** One canonical output: enterprise pubkey address, lovelace only. */
export const maxShapeOutputCbor = (index: number): Buffer =>
  Buffer.concat([
    Buffer.from([0xa2, 0x00, 0x58, 0x1d, 0x60]),
    Buffer.alloc(28, (0x40 + index) % 0x100),
    Buffer.from([0x01, 0x82]),
    encodeCbor(5_000_000n + BigInt(index)),
    Buffer.from([0xa0]),
  ]);
