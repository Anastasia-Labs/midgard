/**
 * The semantics group (`0..18`) of an arm 31 step for builtin `tag` (and
 * optional material constructor tag `materialTag` for the slot 18 semantic
 * memory loop override), mirroring Plutarch `cek_core_builtin_budget` +
 * `psemanticGroupV2`, or null for a tag no semantics group takes.
 */
export const midgardCekSemanticGroup = (
  tag: bigint,
  materialTag?: number,
): number | null => {
  if (tag < 0n || tag > 100n) return null;
  const t = Number(tag);
  if ((t === 29 || t === 30 || t === 33 || t === 34) && materialTag === 1)
    return 18;
  if (t >= 0 && t <= 9) return t >= 2 && t <= 6 ? 9 : 8;
  if (t >= 10 && t <= 25) return 7;
  if (t === 28) return 3;
  if (t === 29 || t === 30) return 0;
  if (t === 31 || t === 32 || t === 35) return 1;
  if (t === 33 || t === 34) return 2;
  if (t === 36) return 3;
  if (t === 37 || t === 42) return 4;
  if ([39, 40, 41, 44, 45, 46].includes(t)) return 5;
  if (t >= 47 && t <= 50) return 6;
  if (t === 51) return 10;
  if (
    t === 53 ||
    t === 60 ||
    t === 67 ||
    t === 71 ||
    t === 72 ||
    (t >= 75 && t <= 79) ||
    t === 84 ||
    t === 85 ||
    t === 86
  ) {
    return 7;
  }
  if (t === 73 || t === 74 || t === 82 || t === 83) return 11;
  if (t === 80) return 12;
  if (t === 87) return 16;
  if (t === 88 || t === 91) return 14;
  if (t === 89 || t === 90) return 2;
  if (t === 92 || t === 93) return 13;
  if (t === 94 || t === 95 || t === 100) return 15;
  if (t === 96 || t === 97 || t === 99) return 17;
  if (t === 98) return 5;
  return null;
};
