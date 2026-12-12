import {
  hasNativeZstd,
  zstdCompressAsync,
  zstdDecompressAsync,
} from "./zstd.js";

class DaCompressionUnavailableError extends Error {
  constructor() {
    super(
      "Native zstd requires Node.js >=22.15.0 (node:zlib zstdCompressSync is unavailable)",
    );
    this.name = "DaCompressionUnavailableError";
  }
}

const assertDaZstdAvailable = (): void => {
  if (!hasNativeZstd()) {
    throw new DaCompressionUnavailableError();
  }
};

export const compressDaPayloadZstd = (
  bytes: Uint8Array,
  level: number,
): Promise<Buffer> => {
  assertDaZstdAvailable();
  if (!Number.isSafeInteger(level) || level < 1 || level > 19) {
    throw new RangeError("DA zstd level must be an integer in [1, 19]");
  }
  return zstdCompressAsync(bytes, level);
};

export const decompressDaPayloadZstd = (
  bytes: Uint8Array,
  maxOutputLength: number,
): Promise<Buffer> => {
  assertDaZstdAvailable();
  if (!Number.isSafeInteger(maxOutputLength) || maxOutputLength <= 0) {
    throw new RangeError("DA zstd maxOutputLength must be a positive integer");
  }
  return zstdDecompressAsync(bytes, maxOutputLength);
};

export const runDaZstdStartupSelfTest = async (): Promise<void> => {
  assertDaZstdAvailable();
  const expected = Buffer.from("midgard-da-zstd-startup-self-test", "utf8");
  const compressed = await compressDaPayloadZstd(expected, 3);
  const actual = await decompressDaPayloadZstd(compressed, expected.length);
  if (!actual.equals(expected)) {
    throw new Error("Native zstd startup self-test round-trip mismatch");
  }
};
