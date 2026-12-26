/** The unified 51-role CEK core chain's table and routing invariants. The
 * applied wiring itself is pinned in `cek-core-chain.transcript.test.ts`. */
import { DEPLOYMENT_MEMBERS } from "@al-ft/midgard-core/deployment-manifest-identity";
import { describe, expect, it } from "vitest";

import {
  CEK_CORE_APPLIED_ORDER,
  CEK_CORE_ARM_HOP_COUNTS,
  CEK_CORE_CHAIN,
  CEK_CORE_GROUP_ENTRIES,
  CEK_CORE_ROLES,
  CEK_CORE_STAGE_TITLES,
  cekCoreContractName,
  cekCoreFailureSlot,
  cekCoreGroup,
  type CekCoreRole,
  cekCoreRoute,
  cekCoreSemanticGroup,
  cekCoreSuccessors,
} from "../src/fraud-proof/contracts/cek-core-chain.js";

const successorsOf = (role: CekCoreRole) =>
  cekCoreSuccessors(CEK_CORE_CHAIN[role]);

const rolesWhere = (kind: string) =>
  CEK_CORE_ROLES.filter((role) => CEK_CORE_CHAIN[role].kind === kind);

describe("the CEK core chain's table", () => {
  it("has 51 roles across 46 distinct titles, settling only at settle", () => {
    expect(CEK_CORE_ROLES).toHaveLength(51);
    expect(rolesWhere("settle")).toEqual(["settle"]);
    expect(new Set(Object.values(CEK_CORE_STAGE_TITLES)).size).toBe(46);
  });

  it("applies each stage after every stage it names, each stage once", () => {
    expect([...CEK_CORE_APPLIED_ORDER].sort()).toEqual(
      [...CEK_CORE_ROLES].sort(),
    );
    const position = new Map(
      CEK_CORE_APPLIED_ORDER.map((role, index) => [role, index]),
    );
    for (const role of CEK_CORE_ROLES)
      for (const next of successorsOf(role))
        expect(position.get(next)!, `${role} -> ${next}`).toBeLessThan(
          position.get(role)!,
        );
  });

  it("reaches every stage from a group's entry", () => {
    const reached = new Set<CekCoreRole>();
    const visit = (role: CekCoreRole): void => {
      if (reached.has(role)) return;
      reached.add(role);
      successorsOf(role).forEach(visit);
    };
    CEK_CORE_GROUP_ENTRIES.forEach(visit);
    expect([...reached].sort()).toEqual([...CEK_CORE_ROLES].sort());
  });

  it("settles each of the 17 core groups after its hop count, on every path", () => {
    expect(CEK_CORE_ARM_HOP_COUNTS).toEqual([
      1n,
      1n,
      1n,
      3n,
      3n,
      4n,
      3n,
      2n,
      3n,
      2n,
      2n,
      1n,
      2n,
      3n,
      2n,
      1n,
      1n,
    ]);
    const paths = (role: CekCoreRole): number[] =>
      role === "settle"
        ? [0]
        : successorsOf(role).flatMap((next) =>
            paths(next).map((hops) => hops + 1),
          );
    CEK_CORE_GROUP_ENTRIES.forEach((entry, group) =>
      expect(new Set(paths(entry)), `group ${group}`).toEqual(
        new Set([Number(CEK_CORE_ARM_HOP_COUNTS[group])]),
      ),
    );
  });

  it("wires 19 semanticBudget slots (0..18) and 8 failureList slots (0..7) settling next", () => {
    expect(CEK_CORE_CHAIN.semanticBudget.to).toHaveLength(19);
    expect(CEK_CORE_CHAIN.semanticFailureRoots.to).toHaveLength(8);
    expect(rolesWhere("failureList")).toEqual([CEK_CORE_GROUP_ENTRIES[7]]);
    for (const next of successorsOf(CEK_CORE_GROUP_ENTRIES[7]))
      expect(successorsOf(next), next).toEqual(["settle"]);
    for (const role of rolesWhere("semantics")) {
      expect(role).toMatch(/Budget$/u);
      for (const next of successorsOf(role))
        expect(successorsOf(next), next).toEqual(["settle"]);
    }
  });

  it("applies one successor kind to each validator, whichever role applies it", () => {
    const kinds = new Map<string, Set<string>>();
    for (const role of CEK_CORE_ROLES) {
      const title = CEK_CORE_STAGE_TITLES[role];
      kinds.set(
        title,
        (kinds.get(title) ?? new Set()).add(CEK_CORE_CHAIN[role].kind),
      );
    }
    for (const [title, kind] of kinds) expect(kind.size, title).toBe(1);
  });

  it("is the manifest's CEK core stage family, one member per role", () => {
    const family = Object.entries(DEPLOYMENT_MEMBERS).flatMap(
      ([contract, member]) =>
        member.familyPaths
          .filter(([path]) => path === "cekCoreStages")
          .map(([, role]) => [role, contract]),
    );
    expect(Object.fromEntries(family)).toEqual(
      Object.fromEntries(
        CEK_CORE_ROLES.map((role) => [role, cekCoreContractName(role)]),
      ),
    );
    expect(family).toHaveLength(CEK_CORE_ROLES.length);
  });
});

describe("CEK core routing helpers", () => {
  it("routes each group and stops at an open semantics or failureSlot pick", () => {
    expect(cekCoreRoute(0)).toEqual(["compute"]);
    expect(cekCoreRoute(3)).toEqual([
      "directScalarRoots",
      "directScalarBudget",
      "directScalar",
    ]);
    expect(cekCoreRoute(5)).toEqual([
      "semanticRoots",
      "semanticResult",
      "semanticBudget",
    ]);
    expect(cekCoreRoute(5, { semantics: 0 })?.at(-1)).toBe("semanticPair");
    expect(cekCoreRoute(5, { semantics: 18 })?.at(-1)).toBe(
      "semanticMemoryLoop",
    );
    expect(cekCoreRoute(7)).toEqual(["semanticFailureRoots"]);
    expect(cekCoreRoute(7, { failureSlot: 2 })).toEqual([
      "semanticFailureRoots",
      "stagedWriteBitsLoop",
    ]);
    expect(cekCoreRoute(15)).toEqual(["semanticMemoryLoop"]);
    expect(cekCoreRoute(16)).toEqual(["stagedBlsFinalLoop"]);
    expect(cekCoreRoute(CEK_CORE_GROUP_ENTRIES.length)).toBeUndefined();
    expect(cekCoreRoute(-1)).toBeUndefined();
    expect(
      cekCoreRoute(5, { semantics: CEK_CORE_CHAIN.semanticBudget.to.length }),
    ).toBeUndefined();
    expect(
      cekCoreRoute(7, {
        failureSlot: CEK_CORE_CHAIN.semanticFailureRoots.to.length,
      }),
    ).toBeUndefined();
  });

  it("routes ReturnCaseConstant material Constr 1 to group 15 and BlsFinal Constr 2 to group 16", () => {
    expect(cekCoreGroup(1n, 41)).toBe(11);
    expect(cekCoreGroup(1n, 41, undefined, 0)).toBe(11);
    expect(cekCoreGroup(1n, 41, undefined, 1)).toBe(15);
    expect(cekCoreGroup(1n, 41, undefined, 2)).toBeUndefined();
    expect(cekCoreGroup(3n, 37)).toBe(8);
    expect(cekCoreGroup(3n, 37, undefined, 0)).toBe(8);
    expect(cekCoreGroup(3n, 37, undefined, 1)).toBe(8);
    expect(cekCoreGroup(3n, 37, undefined, 2)).toBe(16);
    expect(cekCoreGroup(3n, 37, undefined, 3)).toBeUndefined();
  });

  it("routes PV11, O(1) semantic, hashToGroup, and slot-18 memory-loop tags", () => {
    expect(cekCoreSemanticGroup(28n)).toBe(3);
    expect(cekCoreSemanticGroup(32n)).toBe(1);
    expect(cekCoreSemanticGroup(32n, 1)).toBe(1);
    expect(cekCoreSemanticGroup(60n)).toBe(7);
    expect(cekCoreSemanticGroup(67n)).toBe(7);
    expect(cekCoreSemanticGroup(87n)).toBe(16);
    expect(cekCoreSemanticGroup(88n)).toBe(14);
    expect(cekCoreSemanticGroup(89n)).toBe(2);
    expect(cekCoreSemanticGroup(90n)).toBe(2);
    expect(cekCoreSemanticGroup(91n)).toBe(14);
    expect(cekCoreSemanticGroup(92n)).toBe(13);
    expect(cekCoreSemanticGroup(93n)).toBe(13);
    expect(cekCoreSemanticGroup(94n)).toBe(15);
    expect(cekCoreSemanticGroup(95n)).toBe(15);
    expect(cekCoreSemanticGroup(96n)).toBe(17);
    expect(cekCoreSemanticGroup(97n)).toBe(17);
    expect(cekCoreSemanticGroup(98n)).toBe(5);
    expect(cekCoreSemanticGroup(99n)).toBe(17);
    expect(cekCoreSemanticGroup(100n)).toBe(15);
    for (const tag of [29n, 30n, 33n, 34n]) {
      expect(cekCoreSemanticGroup(tag, 1)).toBe(18);
    }
  });

  it("routes all 8 semanticFailureRoots slots including constrData (37) and uncompress (59, 66)", () => {
    expect(cekCoreFailureSlot(37n, null)).toBe(0);
    expect(cekCoreFailureSlot(56n, null)).toBe(0);
    expect(cekCoreFailureSlot(59n, null)).toBe(0);
    expect(cekCoreFailureSlot(60n, null)).toBe(0);
    expect(cekCoreFailureSlot(60n, 8_192n)).toBe(0);
    expect(cekCoreFailureSlot(60n, 8_193n)).toBe(1);
    expect(cekCoreFailureSlot(63n, null)).toBe(0);
    expect(cekCoreFailureSlot(66n, null)).toBe(0);
    expect(cekCoreFailureSlot(67n, null)).toBe(0);
    expect(cekCoreFailureSlot(67n, 8_192n)).toBe(0);
    expect(cekCoreFailureSlot(67n, 8_193n)).toBe(1);
    expect(cekCoreFailureSlot(3n, null)).toBe(1);
    expect(cekCoreFailureSlot(80n, 513n)).toBe(1);
    expect(cekCoreFailureSlot(80n, 512n)).toBe(2);
    expect(cekCoreFailureSlot(92n, null)).toBe(3);
    expect(cekCoreFailureSlot(93n, null)).toBe(3);
    expect(cekCoreFailureSlot(91n, null)).toBe(4);
    expect(cekCoreFailureSlot(94n, null)).toBe(5);
    expect(cekCoreFailureSlot(100n, null)).toBe(5);
    expect(cekCoreFailureSlot(96n, null)).toBe(6);
    expect(cekCoreFailureSlot(97n, null)).toBe(6);
    expect(cekCoreFailureSlot(99n, null)).toBe(6);
    expect(cekCoreFailureSlot(87n, null, 0)).toBe(0);
    expect(cekCoreFailureSlot(87n, null, 1)).toBe(7);
    expect(cekCoreFailureSlot(87n, null, 2)).toBeUndefined();
    for (const totalTag of [88n, 89n, 90n, 95n, 98n]) {
      expect(cekCoreFailureSlot(totalTag, null)).toBeUndefined();
    }
  });
});
