/** A public listener's store and blob files with nothing retained: no
 * held block and no blob file. */
export const nothingRetained = {
  store: {
    getBlockManifest: async () => undefined,
    isHeldBlob: async () => false,
  },
  blobs: { read: async () => undefined },
};
