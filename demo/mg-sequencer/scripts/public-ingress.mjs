import { isIP } from "node:net";

/**
 * The TLS ingress in front of a preprod-public node. The full-stack command
 * (`e2e-stack`) renders it into its run directory and runs it beside the
 * node. TLS ends here; nginx forwards plain HTTP to the node's Unix socket
 * (HTTP_SOCKET_PATH), and the node takes the client address from the
 * X-Midgard-Client-IP header only on that socket. Reads of L2 state go to a
 * separate read node (`mg-node`) on a second socket, and the website
 * (`midgard-app`), when there is one, has a hostname and a socket of its own.
 */
export const publicApiHostname = (env) =>
  originHostname(env.MIDGARD_PUBLIC_API_ORIGIN);

const originHostname = (value) => {
  let origin;
  try {
    origin = new URL(value);
  } catch {
    throw new Error("E_PUBLIC_INGRESS_ORIGIN");
  }
  if (
    origin.protocol !== "https:" ||
    origin.port !== "" ||
    origin.username !== "" ||
    origin.password !== "" ||
    origin.pathname !== "/" ||
    origin.search !== "" ||
    origin.hash !== "" ||
    !/^(?:[a-z0-9](?:[a-z0-9-]{0,61}[a-z0-9])?\.)+[a-z0-9](?:[a-z0-9-]{0,61}[a-z0-9])?$/u.test(
      origin.hostname,
    )
  )
    throw new Error("E_PUBLIC_INGRESS_ORIGIN");
  return origin.hostname;
};
const UNIX_SOCKET_PATH = /^\/[A-Za-z0-9._/-]{1,99}$/u;

export const DEFAULT_SUBMIT_BATCH_BODY_BYTES = 2 * 1024 * 1024;
export const DEFAULT_UPSTREAM_KEEPALIVE = 256;
export const DEFAULT_ACCESS_LOG_MODE = "sampled";
export const DEFAULT_SUBMIT_ACCESS_LOG_SAMPLE_PERCENT = 1;
const TRUSTED_PROXY_MAX_ENTRIES = 64;

/**
 * The routes `mg-node` serves in place of the sequencer, which serves none of
 * them. Its largest JSON body is 128 KiB, and 1 MiB on /tx/evaluate.
 */
const READ_ROUTES = [
  "/utxos",
  "/utxo",
  "/blocks",
  "/block",
  "/tx",
  "/tx-status",
  "/txs",
  "/deposits",
  "/deposit-status",
  "/withdrawals",
  "/withdrawal-status",
  "/bridged-policies",
  "/sync-status",
];
const EVALUATE_ROUTE = "/tx/evaluate";
const READ_BODY_BYTES = 128 * 1024;
const EVALUATE_BODY_BYTES = 1024 * 1024;
/** The website's largest body: a wallet's coins (MAX_BODY_BYTES in midgard-app). */
const SITE_BODY_BYTES = 512 * 1024;

const ipv6Words = (part) =>
  part === ""
    ? []
    : part.split(":").flatMap((group) => {
        if (!group.includes(".")) return [Number.parseInt(group, 16)];
        const [a = 0, b = 0, c = 0, d = 0] = group.split(".").map(Number);
        return [a * 256 + b, c * 256 + d];
      });

const ipBytes = (address) => {
  const family = isIP(address);
  if (family === 4) return Uint8Array.from(address.split(".").map(Number));
  if (family !== 6) return undefined;
  const [head = "", tail] = address.split("::");
  const left = ipv6Words(head);
  const right = tail === undefined ? [] : ipv6Words(tail);
  const words = [
    ...left,
    ...Array(8 - left.length - right.length).fill(0),
    ...right,
  ];
  const bytes = new Uint8Array(16);
  for (let i = 0; i < words.length; i += 1) {
    bytes[2 * i] = words[i] >> 8;
    bytes[2 * i + 1] = words[i] & 0xff;
  }
  const mapped =
    bytes.subarray(0, 10).every((b) => b === 0) &&
    bytes[10] === 0xff &&
    bytes[11] === 0xff;
  return mapped ? undefined : bytes;
};

const isValidTrustedProxyCidr = (entry) => {
  if (typeof entry !== "string" || entry.length === 0 || /\s|;/u.test(entry))
    return false;
  const parts = entry.split("/");
  if (parts.length > 2) return false;
  const [address = "", prefixText] = parts;
  if (address.includes("%")) return false;
  const bytes = ipBytes(address);
  if (bytes === undefined) return false;
  const width = bytes.length * 8;
  const minPrefix = bytes.length === 4 ? 8 : 24;
  const bits =
    prefixText === undefined
      ? width
      : /^[0-9]{1,3}$/u.test(prefixText)
        ? Number(prefixText)
        : Number.NaN;
  if (!(bits >= minPrefix && bits <= width)) return false;
  const masked = new Uint8Array(bytes.length);
  masked.set(bytes.subarray(0, bits >> 3));
  if (bits & 7)
    masked[bits >> 3] = bytes[bits >> 3] & ((0xff << (8 - (bits & 7))) & 0xff);
  return masked.every((byte, idx) => byte === bytes[idx]);
};

const parseTrustedProxyCidrs = (optionValue, envValue) => {
  const source = optionValue ?? envValue;
  if (source === undefined || source === "") return [];
  const rawList = Array.isArray(source)
    ? source
    : typeof source === "string"
      ? source.split(",")
      : null;
  if (rawList === null) throw new Error("E_PUBLIC_INGRESS_TRUSTED_PROXY");
  const normalized = rawList
    .map((entry) =>
      typeof entry === "string" ? entry.trim().toLowerCase() : null,
    )
    .filter((entry) => entry !== "");
  if (
    normalized.length > TRUSTED_PROXY_MAX_ENTRIES ||
    new Set(normalized).size !== normalized.length ||
    normalized.some((entry) => !isValidTrustedProxyCidr(entry))
  )
    throw new Error("E_PUBLIC_INGRESS_TRUSTED_PROXY");
  return normalized;
};

const parseWorkerProcesses = (optionValue, envValue) => {
  const raw = optionValue ?? envValue ?? "auto";
  if (raw === "auto") return "auto";
  const parsed =
    typeof raw === "number"
      ? raw
      : typeof raw === "string" && /^[1-9][0-9]*$/u.test(raw.trim())
        ? Number(raw.trim())
        : Number.NaN;
  if (!Number.isSafeInteger(parsed) || parsed < 1 || parsed > 128)
    throw new Error("E_PUBLIC_INGRESS_WORKERS");
  return parsed.toString();
};

const parseUpstreamKeepalive = (optionValue, envValue) => {
  const raw = optionValue ?? envValue ?? DEFAULT_UPSTREAM_KEEPALIVE;
  const parsed =
    typeof raw === "number"
      ? raw
      : typeof raw === "string" && /^[1-9][0-9]*$/u.test(raw.trim())
        ? Number(raw.trim())
        : Number.NaN;
  if (!Number.isSafeInteger(parsed) || parsed < 1 || parsed > 4_096)
    throw new Error("E_PUBLIC_INGRESS_KEEPALIVE");
  return parsed;
};

const parseAccessLogConfig = (modeOption, sampleOption, envMode, envSample) => {
  const mode = (modeOption ?? envMode ?? DEFAULT_ACCESS_LOG_MODE)
    .toString()
    .trim()
    .toLowerCase();
  if (mode !== "sampled" && mode !== "off" && mode !== "all")
    throw new Error("E_PUBLIC_INGRESS_ACCESS_LOG");
  if (mode !== "sampled") return { mode, samplePercent: 0 };
  const rawSample =
    sampleOption ?? envSample ?? DEFAULT_SUBMIT_ACCESS_LOG_SAMPLE_PERCENT;
  const samplePercent =
    typeof rawSample === "number"
      ? rawSample
      : typeof rawSample === "string" && /^[1-9][0-9]*$/u.test(rawSample.trim())
        ? Number(rawSample.trim())
        : Number.NaN;
  if (
    !Number.isSafeInteger(samplePercent) ||
    samplePercent < 1 ||
    samplePercent > 99
  )
    throw new Error("E_PUBLIC_INGRESS_ACCESS_LOG");
  return { mode, samplePercent };
};

/**
 * Renders the nginx configuration. `socketPath` is the node's socket as
 * mounted in the ingress container; `submitBodyBytes` is the node's largest
 * `/submit` body (one submission envelope); `clientActiveMax` is the node's
 * per-client cap on requests in flight (`CLIENT_ACTIVE_MAX`), which the
 * caller passes from the node's source.
 *
 * The node's own limiter sets the request rates, so nginx refuses no
 * submission for rate. nginx caps concurrent requests per untrusted
 * address at `clientActiveMax`, exempts explicitly configured trusted proxy
 * CIDRs (`trustedProxyCidrs`) from `limit_conn` so `mg-node` edge fleets can
 * multiplex high-RPS traffic without hitting the 16-connection proxy cap, and
 * keeps a per-address rate on health, readiness and admin routes, which no
 * public flood can drain. The refusals nginx makes itself answer in the
 * node's JSON shape with Retry-After; responses from the node pass through
 * untouched.
 *
 * `readSocketPath` is the read node's socket; without it the ingress serves no
 * reads. The read node limits no client itself, so nginx does: a rate per
 * address for reads and a lower one for /tx/evaluate, which runs scripts. The
 * read node being down fails those routes alone.
 *
 * `site` is the website's `{ origin, socketPath }`. It answers on its own
 * hostname only, with a rate per address for pages and a much lower one for
 * the requests that build a transaction, submit one or pay from the faucet.
 *
 * nginx reads a whole `/submit` or `/submit/batch` body before it opens the
 * request to the node: a slow upload holds an nginx buffer (a temp file past
 * `client_body_buffer_size`), never a node ingress or check slot, and the
 * node always sees the body's Content-Length. A body over the route cap gets
 * 413 from nginx and never reaches the node.
 */
export const renderPublicIngress = (
  env,
  {
    socketPath,
    readSocketPath,
    site,
    submitBodyBytes,
    clientActiveMax,
    submitBatchBodyBytes = DEFAULT_SUBMIT_BATCH_BODY_BYTES,
    trustedProxyCidrs,
    workerProcesses,
    upstreamKeepalive,
    accessLogMode,
    submitAccessLogSamplePercent,
  },
) => {
  const hostname = publicApiHostname(env);
  const siteHostname =
    site === undefined ? undefined : originHostname(site.origin);
  if (siteHostname === hostname) throw new Error("E_PUBLIC_INGRESS_ORIGIN");
  for (const path of [
    socketPath,
    ...(readSocketPath === undefined ? [] : [readSocketPath]),
    ...(site === undefined ? [] : [site.socketPath]),
  ])
    if (
      typeof path !== "string" ||
      !UNIX_SOCKET_PATH.test(path) ||
      path.split("/").includes("..")
    )
      throw new Error("E_PUBLIC_INGRESS_SOCKET");
  if (!Number.isSafeInteger(submitBodyBytes) || submitBodyBytes <= 0)
    throw new Error("E_PUBLIC_INGRESS_BODY");
  if (!Number.isSafeInteger(clientActiveMax) || clientActiveMax <= 0)
    throw new Error("E_PUBLIC_INGRESS_CLIENT_ACTIVE");
  if (
    !Number.isSafeInteger(submitBatchBodyBytes) ||
    submitBatchBodyBytes < submitBodyBytes
  )
    throw new Error("E_PUBLIC_INGRESS_BATCH_BODY");
  const trustedCidrs = parseTrustedProxyCidrs(
    trustedProxyCidrs,
    env.MIDGARD_PUBLIC_INGRESS_TRUSTED_PROXY_CIDRS,
  );
  const workers = parseWorkerProcesses(
    workerProcesses,
    env.MIDGARD_PUBLIC_INGRESS_WORKER_PROCESSES,
  );
  const keepalive = parseUpstreamKeepalive(
    upstreamKeepalive,
    env.MIDGARD_PUBLIC_INGRESS_UPSTREAM_KEEPALIVE,
  );
  const accessLog = parseAccessLogConfig(
    accessLogMode,
    submitAccessLogSamplePercent,
    env.MIDGARD_PUBLIC_INGRESS_ACCESS_LOG,
    env.MIDGARD_PUBLIC_INGRESS_ACCESS_LOG_SAMPLE_PERCENT,
  );
  const busy = JSON.stringify({
    error: "HTTP ingress capacity is full",
    errorCode: "E_HTTP_INGRESS_CAPACITY",
  });
  const unavailable = JSON.stringify({
    error: "The node is unavailable; retry later",
    errorCode: "E_HTTP_INGRESS_CAPACITY",
  });
  const limited = JSON.stringify({
    error: "Request rate exceeded",
    errorCode: "E_HTTP_RATE_LIMITED",
  });
  const tooLarge = JSON.stringify({
    error: "Request body exceeds endpoint limit",
  });
  const trustedGeoEntries =
    trustedCidrs.length === 0
      ? ""
      : `\n${trustedCidrs.map((cidr) => `    ${cidr} 1;`).join("\n")}`;
  const accessLogBlock =
    accessLog.mode === "all"
      ? "  access_log /dev/stdout public;"
      : accessLog.mode === "off"
        ? `  map $status $log_error_status { default 0; ~^[45] 1; }
  map "$log_route:$log_error_status" $access_log_enabled { default 1; ~^submit(_batch)?:0$ 0; }
  access_log /dev/stdout public if=$access_log_enabled;`
        : `  split_clients "$request_id" $submit_log_sample { ${accessLog.samplePercent.toString()}% 1; * 0; }
  map $status $log_error_status { default 0; ~^[45] 1; }
  map "$log_route:$log_error_status:$submit_log_sample" $access_log_enabled { default 1; ~^submit(_batch)?:0:0$ 0; }
  access_log /dev/stdout public if=$access_log_enabled;`;
  const reads =
    readSocketPath === undefined
      ? { log: "", cors: "", http: "", server: "" }
      : {
          log: [...READ_ROUTES, EVALUATE_ROUTE]
            .map((route) => ` ${route} ${route.slice(1).replace("/", "_")};`)
            .join(""),
          cors: [...READ_ROUTES, EVALUATE_ROUTE]
            .map((route) => ` ${route} "*";`)
            .join(""),
          http: `
  limit_req_zone $forwarded_client_ip zone=read_ip:8m rate=30r/s;
  limit_req_zone $forwarded_client_ip zone=evaluate_ip:2m rate=2r/s;
  upstream midgard_read {
    server unix:${readSocketPath};
    keepalive ${keepalive.toString()};
    keepalive_requests 100000;
    keepalive_timeout 60s;
  }`,
          server: `
    location ~ ^(${READ_ROUTES.join("|")})$ { client_max_body_size ${READ_BODY_BYTES.toString()}; limit_req zone=read_ip burst=60 nodelay; proxy_request_buffering on; proxy_pass http://midgard_read; }
    location = ${EVALUATE_ROUTE} { client_max_body_size ${EVALUATE_BODY_BYTES.toString()}; limit_req zone=evaluate_ip burst=10 nodelay; proxy_request_buffering on; proxy_pass http://midgard_read; }`,
        };
  const siteUnavailable =
    "The site is restarting. Please try again in a moment.";
  const website =
    site === undefined
      ? ""
      : `
  limit_req_zone $forwarded_client_ip zone=site_ip:4m rate=30r/s;
  limit_req_zone $forwarded_client_ip zone=site_action_ip:4m rate=1r/s;
  limit_conn_zone $forwarded_client_ip zone=site_connections:1m;
  upstream midgard_site {
    server unix:${site.socketPath};
    keepalive 32;
  }
  server {
    listen 8443 ssl;
    http2 on;
    server_name ${siteHostname};
    client_max_body_size ${SITE_BODY_BYTES.toString()};
    limit_conn site_connections 64;
    limit_conn_status 503;
    limit_req_status 429;
    error_page 429 503 = @site_busy;
    error_page 502 504 = @site_unavailable;
    error_page 413 = @site_too_large;
    add_header Strict-Transport-Security "max-age=31536000" always;
    proxy_http_version 1.1;
    proxy_set_header Host ${siteHostname};
    proxy_set_header Connection "";
    proxy_set_header X-Midgard-Client-IP $forwarded_client_ip;
    proxy_connect_timeout 3s;
    proxy_read_timeout 60s;
    location ~ ^/api/(deposit|withdrawal|submit|faucet)$ { limit_req zone=site_action_ip burst=10 nodelay; proxy_pass http://midgard_site; }
    location /api/ { limit_req zone=site_ip burst=120 nodelay; proxy_pass http://midgard_site; }
    location / { limit_req zone=site_ip burst=120 nodelay; error_page 429 503 = @site_busy; error_page 502 504 = @site_unavailable_page; error_page 413 = @site_too_large; proxy_pass http://midgard_site; }
    location @site_busy { default_type application/json; add_header Retry-After 2 always; return 429 '${JSON.stringify({ error: "Too many requests at once. Please try again in a moment.", retryAfterMs: 2_000 })}'; }
    location @site_unavailable { default_type application/json; return 503 '${JSON.stringify({ error: siteUnavailable })}'; }
    location @site_unavailable_page { default_type "text/html; charset=utf-8"; return 503 '<!doctype html><meta name="viewport" content="width=device-width"><meta http-equiv="refresh" content="5"><title>Midgard</title><p>${siteUnavailable}</p>'; }
    location @site_too_large { default_type application/json; return 413 '${JSON.stringify({ error: "That request is too large." })}'; }
  }`;
  return `pid /tmp/nginx.pid;
error_log /dev/stderr warn;
worker_processes ${workers};
events { worker_connections 8192; }
http {
  server_tokens off;
  client_header_buffer_size 1k;
  large_client_header_buffers 2 4k;
  client_body_buffer_size 256k;
  client_header_timeout 10s;
  client_body_timeout 10s;
  send_timeout 10s;
  keepalive_timeout 5s;
  keepalive_requests 10000;
  client_body_temp_path /tmp/client-body;
  proxy_temp_path /tmp/proxy;
  fastcgi_temp_path /tmp/fastcgi;
  uwsgi_temp_path /tmp/uwsgi;
  scgi_temp_path /tmp/scgi;
  map $request_method $log_method { default other; GET GET; POST POST; OPTIONS OPTIONS; }
  map $uri $log_route { default unknown; /healthz healthz; /readyz readyz; /submit submit; /submit/batch submit_batch; /init init; /commit commit;${reads.log} }
  map $uri $cors_origin { default ""; /healthz "*"; /readyz "*"; /pipeline-status "*"; /protocol-info "*"; /submit "*"; /submit/batch "*";${reads.cors} }
  map $cors_origin $cors_expose { default ""; "*" "Retry-After"; }
  log_format public escape=json '{"method":"$log_method","route":"$log_route","status":$status,"bytes":$body_bytes_sent,"seconds":$request_time}';
${accessLogBlock}
  geo $remote_addr $is_trusted_proxy {
    default 0;${trustedGeoEntries}
  }
  map $is_trusted_proxy $limit_conn_key {
    1 "";
    default $binary_remote_addr;
  }
  map "$is_trusted_proxy:$http_x_midgard_client_ip" $forwarded_client_ip {
    default $remote_addr;
    ~^1:(.+)$ $1;
  }
  limit_req_zone $binary_remote_addr zone=liveness_ip:1m rate=10r/s;
  limit_conn_zone $limit_conn_key zone=connections:1m;
  # Plain HTTP to the node over its socket. Idle connections stay open for
  # reuse; the node keeps them 65 s, longer than nginx does, so nginx closes
  # first and never sends on a connection the node is closing.
  upstream midgard_node {
    server unix:${socketPath};
    keepalive ${keepalive.toString()};
    keepalive_requests 100000;
    keepalive_timeout 60s;
  }${reads.http}
  ssl_certificate /run/public/tls-cert.pem;
  ssl_certificate_key /run/secrets/tls-key.pem;
  ssl_protocols TLSv1.3;
  ssl_session_cache shared:TLS:1m;
  server {
    listen 8443 ssl;
    http2 on;
    server_name ${hostname};
    client_max_body_size 64k;
    limit_conn connections ${clientActiveMax.toString()};
    limit_conn_status 503;
    limit_req_status 429;
    error_page 503 = @busy;
    error_page 429 = @limited;
    error_page 502 504 = @unavailable;
    error_page 413 = @too_large;
    add_header Strict-Transport-Security "max-age=31536000" always;
    proxy_pass_request_headers off;
    proxy_set_header Host ${hostname};
    proxy_set_header Connection "";
    proxy_set_header Content-Type $http_content_type;
    proxy_set_header Content-Encoding $http_content_encoding;
    proxy_set_header Origin $http_origin;
    proxy_set_header Access-Control-Request-Method $http_access_control_request_method;
    proxy_set_header Access-Control-Request-Headers $http_access_control_request_headers;
    proxy_set_header Authorization $http_authorization;
    proxy_set_header X-Midgard-Admin-Key $http_x_midgard_admin_key;
    proxy_set_header X-Midgard-Client-IP $forwarded_client_ip;
    proxy_set_header X-Midgard-Trusted-Proxy $is_trusted_proxy;
    proxy_set_header X-Midgard-Admin-Session $http_x_midgard_admin_session;
    proxy_set_header X-Midgard-Admin-Timestamp $http_x_midgard_admin_timestamp;
    proxy_set_header X-Midgard-Admin-Nonce $http_x_midgard_admin_nonce;
    proxy_set_header X-Midgard-Admin-Signature $http_x_midgard_admin_signature;
    proxy_set_header X-Midgard-Operator-Key $http_x_midgard_operator_key;
    proxy_set_header X-Midgard-Operator-Signature $http_x_midgard_operator_signature;
    proxy_http_version 1.1;
    proxy_request_buffering off;
    proxy_buffering off;
    proxy_ignore_client_abort off;
    proxy_next_upstream off;
    proxy_connect_timeout 3s;
    proxy_read_timeout 30s;
    proxy_send_timeout 10s;
    location = /submit { client_max_body_size ${submitBodyBytes.toString()}; proxy_request_buffering on; proxy_pass http://midgard_node; }
    location = /submit/batch { client_max_body_size ${submitBatchBodyBytes.toString()}; proxy_request_buffering on; proxy_pass http://midgard_node; }
    location ~ ^/(healthz|readyz|init|commit|stateQueue|logGlobals|operator/status|admin/session)$ { limit_req zone=liveness_ip burst=30 nodelay; proxy_pass http://midgard_node; }${reads.server}
    location / { proxy_pass http://midgard_node; }
    location @busy { default_type application/json; add_header Retry-After 5 always; add_header Access-Control-Allow-Origin $cors_origin always; add_header Access-Control-Expose-Headers $cors_expose always; return 503 '${busy}'; }
    location @limited { default_type application/json; add_header Retry-After 1 always; add_header Access-Control-Allow-Origin $cors_origin always; add_header Access-Control-Expose-Headers $cors_expose always; return 429 '${limited}'; }
    location @unavailable { default_type application/json; add_header Retry-After 5 always; add_header Access-Control-Allow-Origin $cors_origin always; add_header Access-Control-Expose-Headers $cors_expose always; return 503 '${unavailable}'; }
    location @too_large { default_type application/json; add_header Access-Control-Allow-Origin $cors_origin always; add_header Access-Control-Expose-Headers $cors_expose always; return 413 '${tooLarge}'; }
  }${website}
}
`;
};
