import assert from "node:assert/strict";
import { describe, test } from "node:test";

import {
  DEFAULT_SUBMIT_BATCH_BODY_BYTES,
  DEFAULT_UPSTREAM_KEEPALIVE,
  publicApiHostname,
  renderPublicIngress,
} from "./public-ingress.mjs";

const HOST = "api.example.org";
const ENV = { MIDGARD_PUBLIC_API_ORIGIN: `https://${HOST}` };
const BODY_BYTES = 295_048;
const CLIENT_ACTIVE = 16;
const SOCKET = "/run/midgard-http/node.sock";

export const registerPublicIngressTuningTests = () => {
  const render = (overrides = {}, env = ENV) =>
    renderPublicIngress(env, {
      socketPath: SOCKET,
      submitBodyBytes: BODY_BYTES,
      clientActiveMax: CLIENT_ACTIVE,
      ...overrides,
    });

  describe("public ingress inputs", () => {
    test("refuses an origin that is not a bare HTTPS hostname", () => {
      for (const origin of [
        undefined,
        "http://api.example.org",
        "https://api.example.org:8443",
        "https://api.example.org/v1",
        "https://user@api.example.org",
        "https://api.example.org?x=1",
        "https://api_example.org",
      ])
        assert.throws(
          () => publicApiHostname({ MIDGARD_PUBLIC_API_ORIGIN: origin }),
          /E_PUBLIC_INGRESS_ORIGIN/u,
          String(origin),
        );
      assert.equal(publicApiHostname(ENV), HOST);
    });

    test("refuses a socket path or body cap that could change the configuration", () => {
      for (const socketPath of [
        undefined,
        "node.sock",
        "/run/midgard-http/../node.sock",
        "/run/midgard http/node.sock",
        "/run/node.sock; include /etc/passwd",
        "/run/node.sock'",
        `/run/${"a".repeat(100)}`,
      ])
        assert.throws(() => render({ socketPath }), /E_PUBLIC_INGRESS_SOCKET/u);
      for (const readSocketPath of [
        "read.sock",
        "/run/read.sock; include /etc/passwd",
      ])
        assert.throws(
          () => render({ readSocketPath }),
          /E_PUBLIC_INGRESS_SOCKET/u,
        );
      for (const submitBodyBytes of [undefined, 0, -1, 1.5, "295048", 2 ** 53])
        assert.throws(
          () => render({ submitBodyBytes }),
          /E_PUBLIC_INGRESS_BODY/u,
        );
      for (const clientActiveMax of [undefined, 0, -1, 1.5, "4", 2 ** 53])
        assert.throws(
          () => render({ clientActiveMax }),
          /E_PUBLIC_INGRESS_CLIENT_ACTIVE/u,
        );
    });
  });

  describe("public ingress HTTP/2, keepalive, trusted proxy and batch routing", () => {
    test("enables HTTP/2, auto workers, upstream keepalive >= 256, and /submit/batch route", () => {
      const rendered = render();
      assert.ok(rendered.includes("worker_processes auto;"));
      assert.ok(rendered.includes("listen 8443 ssl;\n    http2 on;"));
      assert.ok(
        rendered.includes(`keepalive ${DEFAULT_UPSTREAM_KEEPALIVE};`),
        "upstream keepalive default >= 256",
      );
      assert.ok(DEFAULT_UPSTREAM_KEEPALIVE >= 256);
      assert.ok(
        rendered.includes(
          "proxy_set_header Content-Encoding $http_content_encoding;",
        ),
      );
      assert.ok(
        rendered.includes(
          `location = /submit/batch { client_max_body_size ${DEFAULT_SUBMIT_BATCH_BODY_BYTES}; proxy_request_buffering on; proxy_pass http://midgard_node; }`,
        ),
      );
      assert.ok(rendered.includes('/submit/batch "*";'));
      assert.ok(rendered.includes("/submit/batch submit_batch;"));
    });

    test("renders warn stderr logging, CORS forwarding and error-only public CORS map", () => {
      const rendered = render();
      for (const line of [
        "error_log /dev/stderr warn;",
        "proxy_set_header Origin $http_origin;",
        "proxy_set_header Access-Control-Request-Method $http_access_control_request_method;",
        "proxy_set_header Access-Control-Request-Headers $http_access_control_request_headers;",
      ])
        assert.ok(rendered.includes(line), line);
      const corsMap = rendered.match(
        /map \$uri \$cors_origin \{([^}]+)\}/u,
      )?.[1];
      assert.ok(corsMap);
      for (const r of [
        "/healthz",
        "/pipeline-status",
        "/protocol-info",
        "/submit",
      ])
        assert.ok(corsMap.includes(`${r} "*";`), r);
      for (const p of ["/init", "/commit", "/admin/session"])
        assert.ok(!corsMap.includes(p), p);
      const addCors =
        /add_header Access-Control-Allow-Origin \$cors_origin always;/gu;
      assert.equal(rendered.match(addCors)?.length, 4);
    });

    test("exempts trusted proxy CIDRs from limit_conn while capping untrusted peers", () => {
      const rendered = render({
        trustedProxyCidrs: ["10.0.0.0/8", "127.0.0.2", "2001:db8::/32"],
      });
      assert.ok(rendered.includes("geo $remote_addr $is_trusted_proxy {"));
      assert.ok(rendered.includes("    10.0.0.0/8 1;"));
      assert.ok(rendered.includes("    127.0.0.2 1;"));
      assert.ok(rendered.includes("    2001:db8::/32 1;"));
      assert.ok(
        rendered.includes(
          'map $is_trusted_proxy $limit_conn_key {\n    1 "";\n    default $binary_remote_addr;\n  }',
        ),
      );
      assert.ok(
        rendered.includes(
          "limit_conn_zone $limit_conn_key zone=connections:1m;",
        ),
      );
      assert.ok(rendered.includes(`limit_conn connections ${CLIENT_ACTIVE};`));
      assert.ok(
        rendered.includes(
          "proxy_set_header X-Midgard-Client-IP $forwarded_client_ip;",
        ),
      );
      assert.ok(
        rendered.includes(
          "proxy_set_header X-Midgard-Trusted-Proxy $is_trusted_proxy;",
        ),
      );
    });

    test("supports configurable/sampled stdout access logging while keeping stderr warnings", () => {
      const sampled = render();
      assert.ok(
        sampled.includes(
          'split_clients "$request_id" $submit_log_sample { 1% 1; * 0; }',
        ),
      );
      assert.ok(
        sampled.includes(
          "access_log /dev/stdout public if=$access_log_enabled;",
        ),
      );
      assert.ok(sampled.includes("error_log /dev/stderr warn;"));

      const sampledFive = render({
        accessLogMode: "sampled",
        submitAccessLogSamplePercent: 5,
      });
      assert.ok(
        sampledFive.includes(
          'split_clients "$request_id" $submit_log_sample { 5% 1; * 0; }',
        ),
      );

      const off = render({ accessLogMode: "off" });
      assert.ok(!off.includes("split_clients"));
      assert.ok(
        off.includes(
          'map "$log_route:$log_error_status" $access_log_enabled { default 1; ~^submit(_batch)?:0$ 0; }',
        ),
      );
      assert.ok(off.includes("error_log /dev/stderr warn;"));

      const all = render({ accessLogMode: "all" });
      assert.ok(all.includes("  access_log /dev/stdout public;\n"));
    });

    test("reads env overrides and rejects invalid proxy CIDRs, workers, keepalive, batch body, or access log settings", () => {
      const fromEnv = render(
        {},
        {
          ...ENV,
          MIDGARD_PUBLIC_INGRESS_TRUSTED_PROXY_CIDRS: "10.1.0.0/16, 127.0.0.2",
          MIDGARD_PUBLIC_INGRESS_WORKER_PROCESSES: "8",
          MIDGARD_PUBLIC_INGRESS_UPSTREAM_KEEPALIVE: "512",
          MIDGARD_PUBLIC_INGRESS_ACCESS_LOG: "sampled",
          MIDGARD_PUBLIC_INGRESS_ACCESS_LOG_SAMPLE_PERCENT: "10",
        },
      );
      assert.ok(fromEnv.includes("worker_processes 8;"));
      assert.ok(fromEnv.includes("keepalive 512;"));
      assert.ok(fromEnv.includes("    10.1.0.0/16 1;"));
      assert.ok(fromEnv.includes("    127.0.0.2 1;"));
      assert.ok(
        fromEnv.includes(
          'split_clients "$request_id" $submit_log_sample { 10% 1; * 0; }',
        ),
      );

      for (const bad of [
        ["0.0.0.0/0"],
        ["10.0.0.1/8"],
        ["127.0.0.1; return 200;"],
        ["not-an-ip"],
        ["127.0.0.1", "127.0.0.1"],
        ["::ffff:10.0.0.1"],
      ])
        assert.throws(
          () => render({ trustedProxyCidrs: bad }),
          /E_PUBLIC_INGRESS_TRUSTED_PROXY/u,
          JSON.stringify(bad),
        );

      for (const bad of [0, -1, 129, "bogus"])
        assert.throws(
          () => render({ workerProcesses: bad }),
          /E_PUBLIC_INGRESS_WORKERS/u,
        );

      for (const bad of [0, -1, 5000, "bogus"])
        assert.throws(
          () => render({ upstreamKeepalive: bad }),
          /E_PUBLIC_INGRESS_KEEPALIVE/u,
        );

      for (const bad of [0, BODY_BYTES - 1, -1, "2097152"])
        assert.throws(
          () => render({ submitBatchBodyBytes: bad }),
          /E_PUBLIC_INGRESS_BATCH_BODY/u,
        );

      for (const bad of [
        { accessLogMode: "verbose" },
        { accessLogMode: "sampled", submitAccessLogSamplePercent: 0 },
        { accessLogMode: "sampled", submitAccessLogSamplePercent: 100 },
      ])
        assert.throws(() => render(bad), /E_PUBLIC_INGRESS_ACCESS_LOG/u);
    });
  });
};
