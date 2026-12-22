/**
 * Stand-ins for the Node built-ins that shared packages import for work only a
 * server does (data-availability payloads, deployment files). The browser
 * never calls that code; if it ever did, it must fail here by name.
 */
const serverOnly = (name: string) => (): never => {
  throw new Error(`${name} is not available in the browser.`);
};

export const createHash = serverOnly("createHash");
export const randomUUID = () => crypto.randomUUID();
export const isDeepStrictEqual = serverOnly("isDeepStrictEqual");
export const zstdCompress = serverOnly("zstdCompress");
export const zstdCompressSync = serverOnly("zstdCompressSync");
export const zstdDecompress = serverOnly("zstdDecompress");
export const zstdDecompressSync = serverOnly("zstdDecompressSync");
export const constants = {};
