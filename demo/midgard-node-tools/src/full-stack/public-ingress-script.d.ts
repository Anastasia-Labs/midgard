declare module "*mg-sequencer/scripts/public-ingress.mjs" {
  export function renderPublicIngress(
    env: Record<string, string | undefined>,
    options: {
      socketPath: string;
      readSocketPath?: string;
      site?: { hostname: string; socketPath: string };
      hostname: string;
      submitBodyBytes: number;
      clientActiveMax: number;
    },
  ): string;
}
