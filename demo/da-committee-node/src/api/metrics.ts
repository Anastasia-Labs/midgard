import type { ServerResponse } from "node:http";

import type { MemberHealthJson } from "../runtime/committee-readiness.js";

/**
 * `GET /metrics` in the Prometheus text format: whether the member is ready,
 * and its health numbers once it has started. That the process is up is the
 * scrape itself (`up`). Alerts: demo/midgard-node-tools/config/public-alert-rules.yml.
 */
export const writeCommitteeMetrics = (
  response: ServerResponse,
  ready: boolean,
  member?: MemberHealthJson,
): void => {
  const families: [name: string, type: "gauge" | "counter", value: number][] = [
    ["da_committee_ready", "gauge", ready ? 1 : 0],
  ];
  if (member !== undefined) {
    families.push(
      ["da_committee_unheld_headers", "gauge", member.unheldHeaders.count],
      [
        "da_committee_rejected_blocks_total",
        "counter",
        member.rejectedBlocks.count,
      ],
    );
    if (member.lastSignedAt !== null)
      families.push([
        "da_committee_last_signed_timestamp_seconds",
        "gauge",
        Date.parse(member.lastSignedAt) / 1_000,
      ]);
  }
  response.writeHead(200, {
    "content-type": "text/plain; version=0.0.4; charset=utf-8",
  });
  response.end(
    families
      .map(
        ([name, type, value]) => `# TYPE ${name} ${type}\n${name} ${value}\n`,
      )
      .join(""),
  );
};
