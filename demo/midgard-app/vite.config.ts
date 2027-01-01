import react from "@vitejs/plugin-react";
import { defineConfig } from "vite";

export default defineConfig({
  plugins: [react()],
  build: {
    outDir: "dist/site",
    // The content security policy allows no data: fonts or scripts.
    assetsInlineLimit: 0,
  },
});
