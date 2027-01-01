/** Profile field name to the Plutarch ProfileConfig / env constant name. */
export declare const timingConstants: Record<string, string>;
export declare const daBondConstants: Record<string, string>;
export declare const economicsConstants: Record<string, string>;
export declare const limitConstants: Record<string, string>;
export declare const allowListConstants: Record<string, string>;
export declare const VERIFIER_PIN_TITLES: Record<string, string>;
export declare const encodeNativeScript: (
  script: Record<string, unknown>,
) => string;
export declare const renderProfileConfig: (
  bindingName: string,
  profile: Record<string, unknown>,
) => string;
export declare const renderPlutarchProfiles: (
  profiles: Record<string, Record<string, unknown>>,
) => string;
export declare const readPlutarchPins: (
  pinsText: string,
) => Record<string, string>;
export declare const renderPinExports: (pinsText: string) => string;
export declare const verifyBlueprintVerifierPins: (
  blueprint: { validators?: Array<{ title: string; hash: string }> },
  pinsText: string,
) => void;
