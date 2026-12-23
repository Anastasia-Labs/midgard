/** The HTTP face of the process: the site, and the JSON API behind it. */
import {
  createServer,
  type IncomingMessage,
  type Server,
  type ServerResponse,
} from "node:http";

import { getAddressDetails } from "@lucid-evolution/lucid";
import { Either, Schema } from "effect";

import { type AppStatus } from "../shared/api.js";
import { clientIp } from "./client-ip.js";
import { type Faucet } from "./faucet.js";
import { Refusal } from "./refusal.js";
import { type Site, type SiteFile } from "./site.js";

/** The largest request read: an address in JSON, with room to spare. */
const MAX_BODY_BYTES = 1_024;

/** A test network address that can hold a payment. */
const isPayable = (address: string): boolean => {
  try {
    const { networkId, paymentCredential } = getAddressDetails(address);
    return networkId === 0 && paymentCredential !== undefined;
  } catch {
    return false;
  }
};

const FaucetPayment = Schema.parseJson(
  Schema.Struct({ address: Schema.String }),
);

/** Reads the address a visitor wants test ada at. */
const readAddress = async (request: IncomingMessage): Promise<string> => {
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
  const decoded = Schema.decodeUnknownEither(FaucetPayment)(
    Buffer.concat(chunks).toString("utf8"),
  );
  if (Either.isLeft(decoded))
    throw new Refusal(400, "That request is not valid.");
  const { address } = decoded.right;
  if (!isPayable(address))
    throw new Refusal(
      400,
      "That is not a Cardano test network address. It starts with addr_test1.",
    );
  return address;
};

export type AppServerOptions = {
  readonly site: Site;
  readonly nodeUrl: string;
  /** Whether only the ingress can reach this server. */
  readonly behindIngress: boolean;
  readonly faucet: Faucet | null;
  readonly status: () => Promise<AppStatus>;
};

export const createAppServer = ({
  site,
  nodeUrl,
  behindIngress,
  faucet,
  status,
}: AppServerOptions): Server => {
  const securityHeaders = {
    "Content-Security-Policy": [
      "default-src 'none'",
      "script-src 'self'",
      "style-src 'self'",
      "font-src 'self'",
      "img-src 'self'",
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

  const payFromFaucet = async (request: IncomingMessage) => {
    const address = await readAddress(request);
    if (faucet === null)
      throw new Refusal(404, "This site has no faucet of its own.");
    return faucet.pay(address, clientIp(request, behindIngress));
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
    if (pathname === "/api/faucet") {
      if (request.method !== "POST")
        throw new Refusal(405, "Send this request with POST.");
      return sendJson(response, 200, await payFromFaucet(request));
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
