/** The HTTP face of the process: the site, and the JSON API behind it. */
import {
  createServer,
  type IncomingMessage,
  type Server,
  type ServerResponse,
} from "node:http";

import { getAddressDetails } from "@lucid-evolution/lucid";
import { Either, Schema } from "effect";

import { type AppStatus, MAX_WALLET_COINS } from "../shared/api.js";
import { type Bridge } from "./bridge.js";
import { clientIp } from "./client-ip.js";
import { type Faucet } from "./faucet.js";
import { Refusal } from "./refusal.js";
import { type Site, type SiteFile } from "./site.js";

const MAX_BODY_BYTES = 512 * 1024;
/** Building a transaction runs its scripts, which holds this process's thread. */
const MAX_BUILDS_AT_ONCE = 4;

const hex = (maxBytes: number) =>
  Schema.String.pipe(
    Schema.pattern(/^(?:[0-9a-f]{2})+$/iu),
    Schema.maxLength(maxBytes * 2),
  );
/** A test network address that can hold a payment. */
const Address = Schema.String.pipe(
  Schema.maxLength(200),
  Schema.filter((text) => {
    try {
      const { networkId, paymentCredential } = getAddressDetails(text);
      return networkId === 0 && paymentCredential !== undefined;
    } catch {
      return false;
    }
  }),
);
const walletCoins = {
  changeAddress: Address,
  utxos: Schema.Array(hex(16_384)).pipe(Schema.maxItems(MAX_WALLET_COINS)),
};
const Deposit = Schema.Struct({
  ...walletCoins,
  l2Address: Address,
  lovelace: Schema.String.pipe(Schema.pattern(/^[1-9]\d{0,16}$/u)),
});
const Withdrawal = Schema.Struct({
  ...walletCoins,
  bodyCbor: hex(8_192),
  signature: Schema.Tuple(hex(32), hex(64)),
});
const Submit = Schema.Struct({ txHash: hex(32), witnessSet: hex(16_384) });
const FaucetPayment = Schema.Struct({ address: Address });

const readJson = async <A>(
  request: IncomingMessage,
  schema: Schema.Schema<A>,
): Promise<A> => {
  // A page on another site cannot send this type without a preflight, which
  // this server never grants.
  if (!/^application\/json\b/u.test(request.headers["content-type"] ?? ""))
    throw new Refusal(415, "Send JSON.");
  const chunks: Buffer[] = [];
  let size = 0;
  for await (const chunk of request as AsyncIterable<Buffer>) {
    size += chunk.length;
    if (size > MAX_BODY_BYTES)
      throw new Refusal(413, "That request is too large.");
    chunks.push(chunk);
  }
  let value: unknown;
  try {
    value = JSON.parse(Buffer.concat(chunks).toString("utf8"));
  } catch {
    throw new Refusal(400, "That request is not valid JSON.");
  }
  const decoded = Schema.decodeUnknownEither(schema)(value);
  if (Either.isLeft(decoded))
    throw new Refusal(400, "That request is missing something or malformed.");
  return decoded.right;
};

export type AppServerOptions = {
  readonly site: Site;
  readonly nodeUrl: string;
  /** Whether only the ingress can reach this server. */
  readonly behindIngress: boolean;
  readonly bridge: Bridge;
  readonly faucet: Faucet | null;
  readonly status: () => Promise<AppStatus>;
};

export const createAppServer = ({
  site,
  nodeUrl,
  behindIngress,
  bridge,
  faucet,
  status,
}: AppServerOptions): Server => {
  const securityHeaders = {
    // 'wasm-unsafe-eval' allows compiling the transaction library's
    // WebAssembly; it does not allow eval.
    "Content-Security-Policy": [
      "default-src 'none'",
      "script-src 'self' 'wasm-unsafe-eval'",
      "style-src 'self'",
      "font-src 'self'",
      // Wallet extensions describe their own icon as a data URI.
      "img-src 'self' data:",
      `connect-src 'self' ${new URL(nodeUrl).origin}`,
      "base-uri 'none'",
      "form-action 'none'",
      "frame-ancestors 'none'",
    ].join("; "),
    "Permissions-Policy": "camera=(), geolocation=(), microphone=()",
    "Referrer-Policy": "no-referrer",
    "X-Content-Type-Options": "nosniff",
  };

  const sendJson = (
    response: ServerResponse,
    statusCode: number,
    body: unknown,
    headers: Readonly<Record<string, string>> = {},
  ): void => {
    response.writeHead(statusCode, {
      ...securityHeaders,
      "Cache-Control": "no-store",
      "Content-Type": "application/json; charset=utf-8",
      ...headers,
    });
    response.end(JSON.stringify(body));
  };

  const sendFile = (
    request: IncomingMessage,
    response: ServerResponse,
    file: SiteFile,
  ): void => {
    const { brotli } = file;
    const compressed =
      brotli !== undefined &&
      String(request.headers["accept-encoding"] ?? "").includes("br");
    const body = compressed ? brotli : file.plain;
    response.writeHead(200, {
      ...securityHeaders,
      "Cache-Control": file.immutable
        ? "public, max-age=31536000, immutable"
        : "no-cache",
      "Content-Length": body.length,
      "Content-Type": file.contentType,
      Vary: "Accept-Encoding",
      ...(compressed ? { "Content-Encoding": "br" } : {}),
    });
    response.end(body);
  };

  let builds = 0;
  const buildSlot = async <T>(build: () => Promise<T>): Promise<T> => {
    if (builds >= MAX_BUILDS_AT_ONCE)
      throw new Refusal(503, "Many people are moving funds right now.", 3_000);
    builds += 1;
    try {
      return await build();
    } finally {
      builds -= 1;
    }
  };

  const post: Readonly<
    Record<string, (request: IncomingMessage) => Promise<unknown>>
  > = {
    "/api/deposit": async (request) => {
      const body = await readJson(request, Deposit);
      return buildSlot(() => bridge.buildDeposit(body));
    },
    "/api/withdrawal": async (request) => {
      const body = await readJson(request, Withdrawal);
      return buildSlot(() => bridge.buildWithdrawal(body));
    },
    "/api/submit": async (request) => ({
      txHash: await bridge.submit(await readJson(request, Submit)),
    }),
    "/api/faucet": async (request) => {
      const { address } = await readJson(request, FaucetPayment);
      if (faucet === null)
        throw new Refusal(404, "This site has no faucet of its own.");
      return faucet.pay(address, clientIp(request, behindIngress));
    },
  };

  const handle = async (
    request: IncomingMessage,
    response: ServerResponse,
  ): Promise<void> => {
    // Matched as sent: a path the ingress did not recognise as an action, and so
    // did not limit as one, must not become one here.
    const [pathname] = request.url!.split("?", 1) as [string];
    const reading = request.method === "GET" || request.method === "HEAD";
    if (pathname === "/healthz" && reading)
      return sendJson(response, 200, { status: "ok" });
    if (pathname === "/api/status" && reading)
      return sendJson(response, 200, await status());
    if (Object.hasOwn(post, pathname)) {
      if (request.method !== "POST")
        throw new Refusal(405, "Send this request with POST.");
      return sendJson(response, 200, await post[pathname]!(request));
    }
    if (pathname.startsWith("/api/")) throw new Refusal(404, "Not found.");
    if (!reading) throw new Refusal(405, "This page can only be read.");
    const file = site.files.get(pathname);
    if (file !== undefined) return sendFile(request, response, file);
    if (pathname.startsWith("/assets/")) throw new Refusal(404, "Not found.");
    return sendFile(request, response, site.page);
  };

  return createServer((request, response) => {
    handle(request, response).catch((cause: unknown) => {
      if (response.headersSent) {
        response.destroy();
        return;
      }
      if (cause instanceof Refusal) {
        const { status: code, message, retryAfterMs } = cause;
        // The rest of a body nobody will read is not worth receiving.
        if (code === 413) response.shouldKeepAlive = false;
        sendJson(
          response,
          code,
          retryAfterMs === undefined
            ? { error: message }
            : { error: message, retryAfterMs },
          retryAfterMs === undefined
            ? {}
            : { "Retry-After": Math.ceil(retryAfterMs / 1000).toString() },
        );
        return;
      }
      console.error(`${request.method ?? ""} ${request.url ?? ""}:`, cause);
      sendJson(response, 500, {
        error: "Something went wrong on our side. Please try again.",
      });
    });
  });
};
