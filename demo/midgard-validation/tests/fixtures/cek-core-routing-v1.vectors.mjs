/**
 * Sweeps the unified Plutarch CEK core routing tables (`cekCoreGroup`,
 * `midgardCekSemanticGroup`, `cekCoreFailureSlot`) over all modes, arms,
 * builtin tags, first-argument sizes, and Wave-5 `materialTag` overrides.
 */

const MODES = Array.from({ length: 10 }, (_, mode) => mode);
const BUILTIN_MODE = 3;
const RETURN_MODE = 1;
const ARMS = Array.from({ length: 43 }, (_, arm) => arm);
const TAGGED_ARMS = new Set([30, 38]);
const TAGS = Array.from({ length: 102 }, (_, tag) => tag);
const SEMANTIC_TAGS = [-1, ...TAGS];
const INPUT_WORDS = [null, 512, 513, 8192, 8193];
const MATERIAL_TAGS = [0, 1];
const BLS_FINAL_MATERIAL_TAGS = [0, 1, 2];

const borders = (routes, at) => routes(at - 1) || routes(at + 1);

export const routingRows = ({ coreGroup, semanticGroup, failureSlot }) => {
  const groupOf = (mode, arm, tag, materialTag = 0) => {
    const group = coreGroup(BigInt(mode), arm, BigInt(tag), materialTag);
    return group === undefined ? null : Number(group);
  };
  const routedCore = [];
  const refusedCore = [];
  for (const mode of MODES) {
    const routesArm = (arm) => groupOf(mode, arm, 0) !== null;
    const routesNone = !ARMS.some(routesArm);
    for (const arm of ARMS) {
      const tags = mode === BUILTIN_MODE && TAGGED_ARMS.has(arm) ? TAGS : [0];
      const materials =
        mode === RETURN_MODE && arm === 41
          ? MATERIAL_TAGS
          : mode === BUILTIN_MODE && arm === 37
            ? BLS_FINAL_MATERIAL_TAGS
            : [0];
      for (const tag of tags) {
        for (const materialTag of materials) {
          const group = groupOf(mode, arm, tag, materialTag);
          if (group !== null)
            routedCore.push({ mode, arm, tag, materialTag, group });
          else if (
            mode === BUILTIN_MODE ||
            borders(routesArm, arm) ||
            (routesNone && arm === 0)
          )
            refusedCore.push({ mode, arm, tag, materialTag });
        }
      }
    }
  }
  const semanticOf = (tag, materialTag = 0) => {
    const group = semanticGroup(BigInt(tag), materialTag);
    return group === null ? null : Number(group);
  };
  const routesTag = (tag) => semanticOf(tag, 0) !== null;
  const slotOf = (tag, inputWords, materialTag = 0) =>
    failureSlot(
      BigInt(tag),
      inputWords === null ? null : BigInt(inputWords),
      materialTag,
    );
  const failureRoutes = (tag) =>
    INPUT_WORDS.some((inputWords) => slotOf(tag, inputWords, 0) !== undefined);
  return {
    coreGroup: { routed: routedCore, refused: refusedCore },
    semanticGroup: {
      routed: SEMANTIC_TAGS.flatMap((tag) =>
        MATERIAL_TAGS.flatMap((materialTag) => {
          const group = semanticOf(tag, materialTag);
          return group === null ? [] : [{ tag, materialTag, group }];
        }),
      ),
      refused: SEMANTIC_TAGS.filter(
        (tag) => !routesTag(tag) && borders(routesTag, tag),
      ).map((tag) => ({ tag })),
    },
    failureSlot: {
      routed: SEMANTIC_TAGS.flatMap((tag) =>
        INPUT_WORDS.flatMap((inputWords) =>
          (tag === 87 ? MATERIAL_TAGS : [0]).flatMap((materialTag) => {
            const slot = slotOf(tag, inputWords, materialTag);
            return slot === undefined
              ? []
              : [{ tag, inputWords, materialTag, slot }];
          }),
        ),
      ),
      refused: SEMANTIC_TAGS.filter(
        (tag) => !failureRoutes(tag) && borders(failureRoutes, tag),
      ).map((tag) => ({ tag })),
    },
  };
};
