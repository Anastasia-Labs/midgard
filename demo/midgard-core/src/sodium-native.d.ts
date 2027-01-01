/**
 * `#sodium-native`: the part of sodium-native that midgard-core calls, which
 * the package's `imports` map to sodium-native under the `node` condition and
 * to `sodium-native.non-node.ts` everywhere else. sodium-native ships no type
 * declarations of its own.
 */
declare module "#sodium-native" {
  /** sodium-native in Node; undefined in every other runtime. */
  const sodium:
    | {
        crypto_sign_verify_detached(
          signature: Uint8Array,
          message: Uint8Array,
          publicKey: Uint8Array,
        ): boolean;
      }
    | undefined;
  export default sodium;
}
