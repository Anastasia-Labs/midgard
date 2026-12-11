import { encodeDaBlockManifest } from "@al-ft/midgard-core/da-messages";

import type { HeldBlock } from "./held-blocks.js";

/** The manifest of a held block, rebuilt from its row and blob list: what a
 * member and the public listener answer `manifest-by-header` with for it. */
export const heldBlockManifest = (
  deploymentFingerprint: string,
  block: Pick<HeldBlock, "header" | "blobs">,
): Buffer =>
  encodeDaBlockManifest({
    deploymentFingerprint: Buffer.from(deploymentFingerprint, "hex"),
    header: block.header,
    blobs: block.blobs,
  });
