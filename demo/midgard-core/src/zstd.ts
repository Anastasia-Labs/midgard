/**
 * Shared native Node.js `node:zlib` zstd Promise wrappers and limit-error
 * classification used by DA compression, soft-feed, and submit-batch codecs.
 */
import * as zlib from "node:zlib";

export const hasNativeZstd = (): boolean =>
  typeof zlib.zstdCompress === "function" &&
  typeof zlib.zstdCompressSync === "function" &&
  typeof zlib.zstdDecompress === "function" &&
  typeof zlib.zstdDecompressSync === "function";

export const isZstdOutputLimitError = (error: unknown): boolean => {
  if (typeof error !== "object" || error === null || !("code" in error)) {
    return false;
  }
  const code = (error as { code?: unknown }).code;
  return (
    code === "ERR_BUFFER_TOO_LARGE" || code === "ZSTD_error_dstSize_tooSmall"
  );
};

export const zstdCompressAsync = (
  bytes: Uint8Array,
  level: number,
): Promise<Buffer> =>
  new Promise((resolve, reject) => {
    zlib.zstdCompress(
      bytes,
      { params: { [zlib.constants.ZSTD_c_compressionLevel]: level } },
      (error, result) => {
        if (error !== null) {
          reject(error);
          return;
        }
        resolve(result);
      },
    );
  });

export const zstdDecompressAsync = (
  bytes: Uint8Array,
  maxOutputLength: number,
): Promise<Buffer> =>
  new Promise((resolve, reject) => {
    zlib.zstdDecompress(bytes, { maxOutputLength }, (error, result) => {
      if (error !== null) {
        reject(error);
        return;
      }
      resolve(result);
    });
  });

export const zstdDecompressSync = (
  bytes: Uint8Array,
  maxOutputLength: number,
): Buffer => zlib.zstdDecompressSync(bytes, { maxOutputLength });
