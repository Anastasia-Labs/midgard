export function plutarchCompilerCheck(options?: {
  readonly env?: NodeJS.ProcessEnv;
}): {
  readonly available: true;
  readonly binary: string;
  readonly detail: string;
};

export function plutarchExporterBinary(options?: {
  readonly root?: string;
  readonly env?: NodeJS.ProcessEnv;
}): string;
