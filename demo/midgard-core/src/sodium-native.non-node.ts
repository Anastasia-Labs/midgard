/**
 * `#sodium-native` outside Node, where there is no native libsodium: the
 * ledger verifier uses libsodium compiled to WebAssembly.
 */
const sodium = undefined;
export default sodium;
