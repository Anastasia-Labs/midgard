import type { AttestationCoordinator } from "./coordinator/coordinator.js";
import type { DaSignatureRecord, StateQueueHeaderRecord } from "./domain.js";
export const coordinatorPostFailedMessage = (
  coordinator: AttestationCoordinator | undefined,
  record: Pick<DaSignatureRecord, "headerHash" | "signerIndex">,
): string => {
  const coordinatorError = coordinator?.lastPublishError?.(record);
  return `failed to publish DA signature for ${record.headerHash} signer ${record.signerIndex.toString()}${coordinatorError === undefined ? "" : `: ${coordinatorError}`}`;
};

export const shouldRepublishSignatureForHeader = (
  coordinator: AttestationCoordinator | undefined,
  status: StateQueueHeaderRecord["status"],
): boolean =>
  coordinator !== undefined &&
  (status === "unattested" || status === "attesting" || status === "attested");
