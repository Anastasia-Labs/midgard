import { type ServiceErrorClassification } from "./service-supervisor.parse-http-probe-sample.js";

const TRANSIENT_PROVIDER_PATTERNS = [
  /fetch failed/i,
  /ECONNRESET/i,
  /ECONNREFUSED/i,
  /\b429\b/,
  /\b503\b/,
  /temporar(?:y|ily) unavailable/i,
  /timeout/i,
];

const FATAL_CONFIG_PATTERNS = [
  /invalid mnemonic/i,
  /missing required env/i,
  /DA_AVAILABILITY_SUBMITTER_KEY_SOURCE/i,
  /signer[-_ ]?index/i,
  /manifest fingerprint mismatch/i,
  /EADDRINUSE/i,
  /unsupported provider/i,
  /missing watcher DB config/i,
];

const FATAL_PROTOCOL_PATTERNS = [
  /insufficient (lovelace|funds)/i,
  /missing collateral/i,
  /value not conserved/i,
  /bad inputs?/i,
  /script integrity/i,
  /hash mismatch/i,
  /partial deployment/i,
  /unfinished local mutation/i,
  /DA payload conflict/i,
  /root_mismatch/i,
  /malformed_da/i,
  /conflicted/i,
];

export const classifyServiceError = ({
  text,
}: {
  readonly text: string;
}): ServiceErrorClassification => {
  const recent404Match = text.match(/\/txs\/([0-9a-f]{64}).*404/i);
  if (recent404Match !== null) {
    const txHash = recent404Match[1]!.toLowerCase();
    return {
      class: "unknown",
      reason: `provider 404 for untracked tx ${txHash}`,
      restartable: false,
    };
  }
  if (FATAL_CONFIG_PATTERNS.some((pattern) => pattern.test(text))) {
    return {
      class: "fatal_config",
      reason: "fatal configuration error matched service logs",
      restartable: false,
    };
  }
  if (FATAL_PROTOCOL_PATTERNS.some((pattern) => pattern.test(text))) {
    return {
      class: "fatal_protocol_or_precondition",
      reason: "fatal protocol/precondition error matched service logs",
      restartable: false,
    };
  }
  if (TRANSIENT_PROVIDER_PATTERNS.some((pattern) => pattern.test(text))) {
    return {
      class: "transient_provider",
      reason: "transient provider/startup error matched service logs",
      restartable: true,
    };
  }
  return {
    class: "unknown",
    reason:
      text.trim().length === 0
        ? "service exited without output"
        : "unclassified service output",
    restartable: false,
  };
};
