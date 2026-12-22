/** The built page, held in memory with its compressed forms. */
import { readdir, readFile } from "node:fs/promises";
import { extname, join, sep } from "node:path";
import { promisify } from "node:util";
import { brotliCompress, constants, gzip } from "node:zlib";

import { type AppConfig, CONFIG_ELEMENT_ID } from "../shared/api.js";

const CONTENT_TYPES: Readonly<Record<string, string>> = {
  ".css": "text/css; charset=utf-8",
  ".html": "text/html; charset=utf-8",
  ".js": "text/javascript; charset=utf-8",
  ".png": "image/png",
  ".svg": "image/svg+xml",
  ".txt": "text/plain; charset=utf-8",
  ".wasm": "application/wasm",
  ".webp": "image/webp",
  ".woff2": "font/woff2",
};
const COMPRESSED = new Set([".css", ".html", ".js", ".svg", ".txt", ".wasm"]);

export type SiteFile = {
  readonly contentType: string;
  /** Files Vite names by their content never change. */
  readonly immutable: boolean;
  readonly plain: Buffer;
  readonly br?: Buffer;
  readonly gzip?: Buffer;
};

export type Site = {
  readonly page: SiteFile;
  /** By URL path. */
  readonly files: ReadonlyMap<string, SiteFile>;
};

const siteFile = async (urlPath: string, plain: Buffer): Promise<SiteFile> => {
  const extension = extname(urlPath);
  const file = {
    contentType: CONTENT_TYPES[extension] ?? "application/octet-stream",
    immutable: urlPath.startsWith("/assets/"),
    plain,
  };
  if (!COMPRESSED.has(extension)) return file;
  const [br, gz] = await Promise.all([
    promisify(brotliCompress)(plain, {
      params: { [constants.BROTLI_PARAM_QUALITY]: 9 },
    }),
    promisify(gzip)(plain, { level: 9 }),
  ]);
  return { ...file, br, gzip: gz };
};

/** `<` cannot end the script element early once it is written as an escape. */
const configScript = (config: AppConfig): string =>
  `<script type="application/json" id="${CONFIG_ELEMENT_ID}">${JSON.stringify(
    config,
  ).replaceAll("<", "\\u003c")}</script>`;

export const loadSite = async (
  directory: string,
  config: AppConfig,
): Promise<Site> => {
  const entries = await readdir(directory, {
    recursive: true,
    withFileTypes: true,
  });
  const files = new Map<string, SiteFile>();
  let page: SiteFile | undefined;
  for (const entry of entries) {
    if (!entry.isFile()) continue;
    const path = join(entry.parentPath, entry.name);
    const urlPath = path.slice(directory.length).split(sep).join("/");
    const contents = await readFile(path);
    if (urlPath === "/index.html")
      page = await siteFile(
        urlPath,
        Buffer.from(
          contents
            .toString("utf8")
            .replace("</head>", () => `${configScript(config)}</head>`),
        ),
      );
    else files.set(urlPath, await siteFile(urlPath, contents));
  }
  if (page === undefined)
    throw new Error(`There is no built site in ${directory}.`);
  return { page, files };
};
