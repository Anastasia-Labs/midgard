/**
 * Exact BLS12-381 $F_p / F_{p^2} / F_{p^6} / F_{p^{12}}$ tower arithmetic,
 * Ate Miller loop, and 6-stage Hayashida–Hayasaka–Teruya Final Exponentiation
 * matching `Midgard.Lib.Cek.Staged.BlsFinal` bit-for-bit.
 */
export const BLS_P =
  0x1a0111ea397fe69a4b1ba7b6434bacd764774b84f38512bf6730d2a0f6b0f6241eabfffeb153ffffb9feffffffffaaabn;
export const BLS_R =
  0x73eda753299d7d483339d80809a1d80553bda402fffe5bfeffffffff00000001n;

const BLS_BETA =
  0x5f19672fdf76ce51ba69c6076a0f77eaddb3a93be6f89688de17d813620a00022e01fffffffefffen;
const G1_1_0 =
  0x1904d3bf02bb0667c231beb4202c0d1f0fd603fd3cbd5f4f7b2443d784bab9c4f67ea53d63e7813d8d0775ed92235fb8n;
const G1_1_1 =
  0xfc3e2b36c4e03288e9e902231f9fb854a14787b6c7b36fec0c8ec971f63c5f282d5ac14d6c7ec22cf78a126ddc4af3n;
const G1_3_C =
  0x6af0e0437ff400b6831e36d6bd17ffe48395dabc2d3435e77f76e17009241c5ee67992f72ec05f4c81084fbede3cc09n;
const G1_5_0 =
  0x5b2cfd9013a5fd8df47fa6b48b1e045f39816240c0b8fee8beadf4d8e9c0566c63a3e6e257f87329b18fae980078116n;
const G1_5_1 =
  0x144e4211384586c16bd3ad4afa99cc9170df3560e77982d0db45f3536814f0bd5871c1908bd478cd1ee605167ff82995n;

export type Fp2 = readonly [bigint, bigint];
export type Fp6 = readonly [Fp2, Fp2, Fp2];
export type Fp12 = readonly [Fp6, Fp6];

const modP = (x: bigint): bigint => ((x % BLS_P) + BLS_P) % BLS_P;
const negP = (x: bigint): bigint => (x === 0n ? 0n : BLS_P - x);

const powModP = (base: bigint, exp: bigint): bigint => {
  let r = 1n;
  let b = modP(base);
  let e = exp;
  while (e > 0n) {
    if ((e & 1n) === 1n) r = (r * b) % BLS_P;
    b = (b * b) % BLS_P;
    e >>= 1n;
  }
  return r;
};

const fp2Add = (a: Fp2, b: Fp2): Fp2 => [a[0] + b[0], a[1] + b[1]];
const fp2Sub = (a: Fp2, b: Fp2): Fp2 => [a[0] - b[0], a[1] - b[1]];
const fp2Xi = (a: Fp2): Fp2 => [a[0] - a[1], a[0] + a[1]];
const fp2MulU = (a: Fp2, b: Fp2): Fp2 => {
  const aa = a[0] * b[0];
  const bb = a[1] * b[1];
  return [aa - bb, (a[0] + a[1]) * (b[0] + b[1]) - aa - bb];
};
const fp2SqrU = (a: Fp2): Fp2 => [
  (a[0] + a[1]) * (a[0] - a[1]),
  (a[0] + a[0]) * a[1],
];
const fp2Mod = (a: Fp2): Fp2 => [modP(a[0]), modP(a[1])];
const fp2Neg = (a: Fp2): Fp2 => [negP(a[0]), negP(a[1])];
const fp2Conj = (a: Fp2): Fp2 => [a[0], negP(a[1])];
const fp2Scale = (s: bigint, a: Fp2): Fp2 => [modP(s * a[0]), modP(s * a[1])];
const fp2Mul = (a: Fp2, b: Fp2): Fp2 => fp2Mod(fp2MulU(a, b));
const fp2Sqr = (a: Fp2): Fp2 => fp2Mod(fp2SqrU(a));
const fp2Inv = (a: Fp2): Fp2 => {
  const norm = modP(a[0] * a[0] + a[1] * a[1]);
  const invN = powModP(norm, BLS_P - 2n);
  return [modP(a[0] * invN), modP(-a[1] * invN)];
};

const fp6Add = (a: Fp6, b: Fp6): Fp6 => [
  fp2Add(a[0], b[0]),
  fp2Add(a[1], b[1]),
  fp2Add(a[2], b[2]),
];
const fp6Sub = (a: Fp6, b: Fp6): Fp6 => [
  fp2Sub(a[0], b[0]),
  fp2Sub(a[1], b[1]),
  fp2Sub(a[2], b[2]),
];
const fp6MulV = (a: Fp6): Fp6 => [fp2Xi(a[2]), a[0], a[1]];
const fp6Mod = (a: Fp6): Fp6 => [fp2Mod(a[0]), fp2Mod(a[1]), fp2Mod(a[2])];
const fp6Neg = (a: Fp6): Fp6 => [fp2Neg(a[0]), fp2Neg(a[1]), fp2Neg(a[2])];
const fp6MulU = (a: Fp6, b: Fp6): Fp6 => {
  const t0 = fp2MulU(a[0], b[0]);
  const t1 = fp2MulU(a[1], b[1]);
  const t2 = fp2MulU(a[2], b[2]);
  const c0 = fp2Add(
    t0,
    fp2Xi(
      fp2Sub(fp2Sub(fp2MulU(fp2Add(a[1], a[2]), fp2Add(b[1], b[2])), t1), t2),
    ),
  );
  const c1 = fp2Add(
    fp2Sub(fp2Sub(fp2MulU(fp2Add(a[0], a[1]), fp2Add(b[0], b[1])), t0), t1),
    fp2Xi(t2),
  );
  const c2 = fp2Add(
    fp2Sub(fp2Sub(fp2MulU(fp2Add(a[0], a[2]), fp2Add(b[0], b[2])), t0), t2),
    t1,
  );
  return [c0, c1, c2];
};
const fp6Mul01U = (a: Fp6, d0: Fp2, d1: Fp2): Fp6 => {
  const t0 = fp2MulU(a[0], d0);
  const t1 = fp2MulU(a[1], d1);
  return [
    fp2Add(t0, fp2Xi(fp2MulU(a[2], d1))),
    fp2Sub(fp2Sub(fp2MulU(fp2Add(a[0], a[1]), fp2Add(d0, d1)), t0), t1),
    fp2Add(t1, fp2MulU(a[2], d0)),
  ];
};
const fp6Inv = (a: Fp6): Fp6 => {
  const t0 = fp2Mod(fp2Sub(fp2SqrU(a[0]), fp2Xi(fp2MulU(a[1], a[2]))));
  const t1 = fp2Mod(fp2Sub(fp2Xi(fp2SqrU(a[2])), fp2MulU(a[0], a[1])));
  const t2 = fp2Mod(fp2Sub(fp2SqrU(a[1]), fp2MulU(a[0], a[2])));
  const denom = fp2Mod(
    fp2Add(
      fp2MulU(a[0], t0),
      fp2Xi(fp2Add(fp2MulU(a[2], t1), fp2MulU(a[1], t2))),
    ),
  );
  const dInv = fp2Inv(denom);
  return [fp2Mul(t0, dInv), fp2Mul(t1, dInv), fp2Mul(t2, dInv)];
};

const FP2_ZERO: Fp2 = [0n, 0n];
export const FP12_ONE: Fp12 = [
  [[1n, 0n], FP2_ZERO, FP2_ZERO],
  [FP2_ZERO, FP2_ZERO, FP2_ZERO],
];

export const fp12ToList = (f: Fp12): bigint[] => [
  f[0][0][0],
  f[0][0][1],
  f[0][1][0],
  f[0][1][1],
  f[0][2][0],
  f[0][2][1],
  f[1][0][0],
  f[1][0][1],
  f[1][1][0],
  f[1][1][1],
  f[1][2][0],
  f[1][2][1],
];

export const fp12IsOne = (f: Fp12): boolean => {
  const xs = fp12ToList(f);
  return xs[0] === 1n && xs.slice(1).every((x) => x === 0n);
};

export const fp12Conj = (f: Fp12): Fp12 => [f[0], fp6Neg(f[1])];

export const fp12Mul = (a: Fp12, b: Fp12): Fp12 => {
  const t0 = fp6MulU(a[0], b[0]);
  const t1 = fp6MulU(a[1], b[1]);
  const t01 = fp6MulU(fp6Add(a[0], a[1]), fp6Add(b[0], b[1]));
  return [fp6Mod(fp6Add(t0, fp6MulV(t1))), fp6Mod(fp6Sub(fp6Sub(t01, t0), t1))];
};

const fp12Sqr = (a: Fp12): Fp12 => {
  const ab = fp6MulU(a[0], a[1]);
  const sq = fp6MulU(fp6Add(a[0], a[1]), fp6Add(a[0], fp6MulV(a[1])));
  return [fp6Mod(fp6Sub(fp6Sub(sq, ab), fp6MulV(ab))), fp6Mod(fp6Add(ab, ab))];
};

const fp12MulBy014 = (a: Fp12, d0: Fp2, d1: Fp2, d4: Fp2): Fp12 => {
  const aa = fp6Mul01U(a[0], d0, d1);
  const bb: Fp6 = [
    fp2Xi(fp2MulU(a[1][2], d4)),
    fp2MulU(a[1][0], d4),
    fp2MulU(a[1][1], d4),
  ];
  const cc = fp6Mul01U(fp6Add(a[0], a[1]), d0, fp2Add(d1, d4));
  return [fp6Mod(fp6Add(aa, fp6MulV(bb))), fp6Mod(fp6Sub(fp6Sub(cc, aa), bb))];
};

const fp12Inv = (a: Fp12): Fp12 => {
  const t = fp6Mod(fp6Sub(fp6MulU(a[0], a[0]), fp6MulV(fp6MulU(a[1], a[1]))));
  const tInv = fp6Inv(t);
  return [fp6Mod(fp6MulU(a[0], tInv)), fp6Neg(fp6Mod(fp6MulU(a[1], tInv)))];
};

const fp4SqrU = (a: Fp2, b: Fp2): readonly [Fp2, Fp2] => {
  const t0 = fp2SqrU(a);
  const t1 = fp2SqrU(b);
  return [fp2Add(t0, fp2Xi(t1)), fp2Sub(fp2Sub(fp2SqrU(fp2Add(a, b)), t0), t1)];
};

const triSub = (t: Fp2, o: Fp2): Fp2 => [
  modP(3n * t[0] - 2n * o[0]),
  modP(3n * t[1] - 2n * o[1]),
];
const triAdd = (t: Fp2, o: Fp2): Fp2 => [
  modP(3n * t[0] + 2n * o[0]),
  modP(3n * t[1] + 2n * o[1]),
];

export const fp12CycSqr = (f: Fp12): Fp12 => {
  const [a0, a1, a2] = f[0];
  const [b0, b1, b2] = f[1];
  const [t00, t01] = fp4SqrU(a0, b1);
  const [t10, t11] = fp4SqrU(b0, a2);
  const [t20, t21] = fp4SqrU(a1, b2);
  return [
    [triSub(t00, a0), triSub(t10, a1), triSub(t20, a2)],
    [triAdd(fp2Xi(t21), b0), triAdd(t01, b1), triAdd(t11, b2)],
  ];
};

export const fp12Frob1 = (f: Fp12): Fp12 => {
  const [a0, a1, a2] = f[0];
  const [b0, b1, b2] = f[1];
  const s12 = BLS_P - BLS_BETA - 1n;
  const c1 = fp2Conj(a1);
  const ca1: Fp2 = [modP(-c1[1] * s12), modP(c1[0] * s12)];
  return [
    [fp2Conj(a0), ca1, fp2Scale(BLS_P - BLS_BETA, fp2Conj(a2))],
    [
      fp2Mul(fp2Conj(b0), [G1_1_0, G1_1_1]),
      fp2Scale(G1_3_C, fp2Xi(fp2Conj(b1))),
      fp2Mul(fp2Conj(b2), [G1_5_0, G1_5_1]),
    ],
  ];
};

export const fp12Frob2 = (f: Fp12): Fp12 => {
  const [a0, a1, a2] = f[0];
  const [b0, b1, b2] = f[1];
  return [
    [a0, fp2Scale(BLS_BETA, a1), fp2Scale(BLS_P - BLS_BETA - 1n, a2)],
    [fp2Scale(BLS_BETA + 1n, b0), fp2Neg(b1), fp2Scale(BLS_P - BLS_BETA, b2)],
  ];
};

const fp12CycSqrN = (n: number, f: Fp12): Fp12 => {
  let acc = f;
  for (let i = 0; i < n; i += 1) acc = fp12CycSqr(acc);
  return acc;
};

export const fp12PowXHalf0 = (f: Fp12): Fp12 => {
  const step = (n: number, acc: Fp12): Fp12 => fp12Mul(fp12CycSqrN(n, acc), f);
  return fp12CycSqrN(16, step(9, step(3, step(2, step(1, f)))));
};

export const fp12PowXHalf1 = (base: Fp12, mid: Fp12): Fp12 =>
  fp12Conj(fp12CycSqrN(16, fp12Mul(fp12CycSqrN(16, mid), base)));

export const fp12PowX = (f: Fp12): Fp12 => fp12PowXHalf1(f, fp12PowXHalf0(f));

export type G2Proj = readonly [Fp2, Fp2, Fp2];

export const g2ProjToList = (t: G2Proj): bigint[] => [
  t[0][0],
  t[0][1],
  t[1][0],
  t[1][1],
  t[2][0],
  t[2][1],
];

const doubleLine = (
  t: G2Proj,
  px3: bigint,
  negPy: bigint,
): readonly [G2Proj, Fp2, Fp2, Fp2] => {
  const [x, y, z] = t;
  const a = fp2Mul(x, y);
  const b = fp2Sqr(y);
  const c = fp2Sqr(z);
  const e: Fp2 = [modP(12n * (c[0] - c[1])), modP(12n * (c[0] + c[1]))];
  const f: Fp2 = [3n * e[0], 3n * e[1]];
  const g = fp2Mod(fp2Add(b, f));
  const h = fp2Mod(fp2Sub(fp2Sub(fp2SqrU(fp2Add(y, z)), b), c));
  const j = fp2Sqr(x);
  const e2 = fp2SqrU(e);
  const abmf = fp2MulU(a, fp2Sub(b, f));
  const x3: Fp2 = [modP(abmf[0] + abmf[0]), modP(abmf[1] + abmf[1])];
  const g2 = fp2SqrU(g);
  const y3: Fp2 = [modP(g2[0] - 12n * e2[0]), modP(g2[1] - 12n * e2[1])];
  const bh = fp2MulU(b, h);
  const z3: Fp2 = [modP(4n * bh[0]), modP(4n * bh[1])];
  return [
    [x3, y3, z3],
    fp2Mod(fp2Sub(e, b)),
    fp2Scale(px3, j),
    fp2Scale(negPy, h),
  ];
};

const addLine = (
  t: G2Proj,
  qx: Fp2,
  qy: Fp2,
  px: bigint,
  negPy: bigint,
): readonly [G2Proj, Fp2, Fp2, Fp2] => {
  const [x1, y1, z1] = t;
  const theta = fp2Mod(fp2Sub(y1, fp2MulU(qy, z1)));
  const lam = fp2Mod(fp2Sub(x1, fp2MulU(qx, z1)));
  const t2 = fp2Sqr(theta);
  const l2 = fp2Sqr(lam);
  const l3 = fp2Mul(l2, lam);
  const x1l2 = fp2Mul(x1, l2);
  const a = fp2Mod(fp2Sub(fp2Add(fp2MulU(t2, z1), l3), fp2Add(x1l2, x1l2)));
  const x3 = fp2Mul(lam, a);
  const y3 = fp2Mod(fp2Sub(fp2MulU(theta, fp2Sub(x1l2, a)), fp2MulU(l3, y1)));
  const z3 = fp2Mul(l3, z1);
  return [
    [x3, y3, z3],
    fp2Mod(fp2Sub(fp2MulU(qy, lam), fp2MulU(qx, theta))),
    fp2Scale(px, theta),
    fp2Scale(negPy, lam),
  ];
};

export type MillerSubStageState = Readonly<{
  sub: bigint;
  tProj: bigint[];
  fMid: bigint[];
}>;

/**
 * Runs the 7-sub-stage BLS12-381 Ate Miller loop (`Chunk 0` + `sub = 1..6`):
 * - Chunk 0: `[1, 2, 3]` doublings+adds -> emits `sub = 1`
 * - Sub 1: `9` doublings + add -> emits `sub = 2`
 * - Sub 2: `11` doublings -> emits `sub = 3`
 * - Sub 3: `11` doublings -> emits `sub = 4`
 * - Sub 4: `10` doublings + add -> emits `sub = 5`
 * - Sub 5: `8` doublings -> emits `sub = 6`
 * - Sub 6: `8` doublings + `fp12Conj` -> final `ml`
 */
export const planMillerLoopSubStages = (
  px: bigint,
  py: bigint,
  qx0: bigint,
  qx1: bigint,
  qy0: bigint,
  qy1: bigint,
): {
  readonly midStates: readonly MillerSubStageState[];
  readonly ml: Fp12;
} => {
  const px3 = modP(3n * px);
  const negPy = negP(py);
  const qx: Fp2 = [qx0, qx1];
  const qy: Fp2 = [qy0, qy1];
  let t: G2Proj = [qx, qy, [1n, 0n]];
  let f: Fp12 = FP12_ONE;
  const doubleN = (n: number): void => {
    for (let i = 0; i < n; i += 1) {
      const [tNext, d0, d1, d4] = doubleLine(t, px3, negPy);
      t = tNext;
      f = fp12MulBy014(fp12Sqr(f), d0, d1, d4);
    }
  };
  const stepAdd = (n: number): void => {
    doubleN(n);
    const [tNext, d0, d1, d4] = addLine(t, qx, qy, px, negPy);
    t = tNext;
    f = fp12MulBy014(f, d0, d1, d4);
  };
  const snap = (sub: bigint): MillerSubStageState => ({
    sub,
    tProj: g2ProjToList(t),
    fMid: fp12ToList(f),
  });
  // Chunk 0: steps 1, 2, 3 (6 doublings + 3 adds)
  stepAdd(1);
  stepAdd(2);
  stepAdd(3);
  const s1 = snap(1n);
  // Sub 1: 9 doublings + add
  stepAdd(9);
  const s2 = snap(2n);
  // Sub 2: 11 doublings
  doubleN(11);
  const s3 = snap(3n);
  // Sub 3: 11 doublings
  doubleN(11);
  const s4 = snap(4n);
  // Sub 4: 10 doublings + add (cumulative 32 since sub 1)
  stepAdd(10);
  const s5 = snap(5n);
  // Sub 5: 8 doublings
  doubleN(8);
  const s6 = snap(6n);
  // Sub 6: 8 doublings + conj
  doubleN(8);
  return { midStates: [s1, s2, s3, s4, s5, s6], ml: fp12Conj(f) };
};

export const millerLoopFp12 = (
  px: bigint,
  py: bigint,
  qx0: bigint,
  qx1: bigint,
  qy0: bigint,
  qy1: bigint,
): Fp12 => planMillerLoopSubStages(px, py, qx0, qx1, qy0, qy1).ml;

export const fp12FinalExpEasy = (f: Fp12): Fp12 => {
  const f1 = fp12Mul(fp12Conj(f), fp12Inv(f));
  return fp12Mul(fp12Frob2(f1), f1);
};

export const fp12FinalExpFinishFromT8 = (
  fOrig: Fp12,
  t6: Fp12,
  t8: Fp12,
): Fp12 => {
  const t9 = fp12Mul(fp12Mul(t8, fp12Frob2(t6)), fp12Conj(t6));
  const f3 = fp12Mul(fp12CycSqr(fOrig), fOrig);
  return fp12Mul(t9, f3);
};

/** Computes the 11-stage (`0..10`) split HHT Final Exponentiation states. */
export const planFp12FinalExpStages = (
  acc: Fp12,
): {
  readonly stages: readonly {
    readonly nextStage: bigint;
    readonly fp12: bigint[];
    readonly aux: bigint[][];
  }[];
  readonly boolVal: boolean;
} => {
  const fe = fp12FinalExpEasy(acc);
  const feD = fp12ToList(fe);
  const m1 = fp12PowXHalf0(fe);
  const t2 = fp12Mul(fp12PowXHalf1(fe, m1), fp12Conj(fe));
  const t2D = fp12ToList(t2);
  const m2 = fp12PowXHalf0(t2);
  const t4 = fp12Mul(fp12PowXHalf1(t2, m2), fp12Conj(t2));
  const t4D = fp12ToList(t4);
  const m3 = fp12PowXHalf0(t4);
  const t6 = fp12Mul(fp12PowXHalf1(t4, m3), fp12Frob1(t4));
  const t6D = fp12ToList(t6);
  const m4 = fp12PowXHalf0(t6);
  const t7 = fp12PowXHalf1(t6, m4);
  const t7D = fp12ToList(t7);
  const m5 = fp12PowXHalf0(t7);
  const t8 = fp12PowXHalf1(t7, m5);
  const finalVal = fp12FinalExpFinishFromT8(fe, t6, t8);
  return {
    stages: [
      { nextStage: 1n, fp12: feD, aux: [feD] },
      { nextStage: 2n, fp12: fp12ToList(m1), aux: [feD] },
      { nextStage: 3n, fp12: t2D, aux: [feD] },
      { nextStage: 4n, fp12: fp12ToList(m2), aux: [feD, t2D] },
      { nextStage: 5n, fp12: t4D, aux: [feD] },
      { nextStage: 6n, fp12: fp12ToList(m3), aux: [feD, t4D] },
      { nextStage: 7n, fp12: t6D, aux: [feD, t6D] },
      { nextStage: 8n, fp12: fp12ToList(m4), aux: [feD, t6D] },
      { nextStage: 9n, fp12: t7D, aux: [feD, t6D] },
      { nextStage: 10n, fp12: fp12ToList(m5), aux: [feD, t6D, t7D] },
    ],
    boolVal: fp12IsOne(finalVal),
  };
};
