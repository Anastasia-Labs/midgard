/** The HTTP face of the process: the site, and the JSON API behind it. */
import {
  createServer,
  type IncomingMessage,
  type Server,
  type ServerResponse,
} from "node:http";

import { type AppStatus } from "../shared/api.js";
import { type Site, type SiteFile } from "./site.js";

export type AppServerOptions = {
  readonly site: Site;
  readonly nodeUrl: string;
  readonly status: () => Promise<AppStatus>;
};

export const createAppServer = ({
  site,
  nodeUrl,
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
  ): void => {
    response.writeHead(statusCode, {
      ...securityHeaders,
      "Cache-Control": "no-store",
      "Content-Type": "application/json; charset=utf-8",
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

  const handle = async (
    request: IncomingMessage,
    response: ServerResponse,
  ): Promise<void> => {
    if (request.method !== "GET" && request.method !== "HEAD")
      return sendJson(response, 405, { error: "This site can only be read." });
    const [pathname] = request.url!.split("?", 1) as [string];
    if (pathname === "/healthz")
      return sendJson(response, 200, { status: "ok" });
    if (pathname === "/api/status")
      return sendJson(response, 200, await status());
    const file = site.files.get(pathname);
    if (file !== undefined) return sendFile(request, response, file);
    if (/^\/(?:api|assets)\//u.test(pathname))
      return sendJson(response, 404, { error: "Not found." });
    return sendFile(request, response, site.page);
  };

  return createServer((request, response) => {
    handle(request, response).catch((cause: unknown) => {
      if (response.headersSent) {
        response.destroy();
        return;
      }
      console.error(`${request.method ?? ""} ${request.url ?? ""}:`, cause);
      sendJson(response, 500, {
        error: "Something went wrong on our side. Please try again.",
      });
    });
  });
};
