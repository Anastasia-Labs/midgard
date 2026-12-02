import type { DaSignatureRecord } from "../domain.js";

export interface AttestationCoordinator {
  lastPublishError?(
    record: Pick<DaSignatureRecord, "headerHash">,
  ): string | undefined;
  publishSignature(
    record: DaSignatureRecord,
  ): Promise<"posted" | "post_failed">;
}
