import { SELECTED_DEPLOYMENT_PROFILE } from "@al-ft/midgard-core/deployment-profile";

import { isPublicDeploymentProfile } from "./listen-public-http.js";

export type PublicSubmissionDiagnosticCode =
  | "E_INVALID_CANONICAL_TX"
  | "E_INVALID_NATIVE_TX"
  | "E_TX_ID_BYTES_CONFLICT";

export const publicSubmissionDiagnostic = (
  detail: string,
  code: PublicSubmissionDiagnosticCode,
  profileName: string = SELECTED_DEPLOYMENT_PROFILE.name,
): string => (isPublicDeploymentProfile(profileName) ? code : detail);
