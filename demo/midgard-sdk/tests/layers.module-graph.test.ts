/**
 * Static contract, not runtime behaviour: the SDK's layer subpaths depend in
 * one direction. The run-time graph of a layer, followed from the source file
 * its export declares, never contains the root, the entry of a layer outside
 * its `LAYERS` row, or a module such an entry loads directly, so loading a
 * layer never loads a layer above it. The root re-exports exactly the layer
 * entries, lowest first, so `@al-ft/midgard-sdk` keeps every name.
 *
 * A name, value or type, is exported by one layer only: the lowest layer that
 * loads the module declaring it. A test runner mocks a module specifier, so a
 * stub on one layer would not reach code that reads the same name through
 * another; with one exporter there is one specifier to mock (or the root).
 *
 * The graph follows static imports and re-exports and every `import()`: one
 * whose specifier is not a string literal fails here. Type-only imports and
 * re-exports are not followed: they are erased before run time.
 */
import { existsSync, readdirSync, readFileSync } from "node:fs";
import { dirname, join, relative, resolve } from "node:path";
import { fileURLToPath } from "node:url";

import ts from "typescript";
import { describe, expect, it } from "vitest";

const packageRoot = resolve(dirname(fileURLToPath(import.meta.url)), "..");

/** Lowest layer first; each layer with the layers it may import. */
const LAYERS: readonly (readonly [string, readonly string[]])[] = [
  ["./core", []],
  ["./state-queue", ["./core"]],
  ["./da", ["./core", "./state-queue"]],
  ["./operators", ["./core", "./state-queue"]],
  ["./users", ["./core", "./state-queue"]],
  ["./deployment", ["./core", "./state-queue", "./da"]],
  ["./fraud-proof", ["./core", "./state-queue", "./da", "./deployment"]],
];

const manifest = JSON.parse(
  readFileSync(resolve(packageRoot, "package.json"), "utf8"),
) as { readonly exports: Record<string, Record<string, string>> };

const declaredEntry = (subpath: string): string => {
  const source = manifest.exports[subpath]?.["midgard-source"];
  if (source === undefined) {
    throw new Error(`package.json declares no ${subpath} source export`);
  }
  return resolve(packageRoot, source);
};

const typeOnly = (statement: ts.ImportDeclaration | ts.ExportDeclaration) => {
  if (ts.isExportDeclaration(statement)) {
    const clause = statement.exportClause;
    return (
      statement.isTypeOnly ||
      (clause !== undefined &&
        ts.isNamedExports(clause) &&
        clause.elements.length > 0 &&
        clause.elements.every((element) => element.isTypeOnly))
    );
  }
  const clause = statement.importClause;
  const bindings = clause?.namedBindings;
  return (
    clause?.isTypeOnly === true ||
    (clause?.name === undefined &&
      bindings !== undefined &&
      ts.isNamedImports(bindings) &&
      bindings.elements.length > 0 &&
      bindings.elements.every((element) => element.isTypeOnly))
  );
};

/** The `import()` calls anywhere in `source`. */
const dynamicImports = (source: ts.SourceFile): ts.CallExpression[] => {
  const calls: ts.CallExpression[] = [];
  const visit = (node: ts.Node): void => {
    if (
      ts.isCallExpression(node) &&
      node.expression.kind === ts.SyntaxKind.ImportKeyword
    ) {
      calls.push(node);
    }
    ts.forEachChild(node, visit);
  };
  visit(source);
  return calls;
};

const resolveLocal = (file: string, specifier: string): string => {
  const target = resolve(dirname(file), specifier.replace(/\.js$/u, ".ts"));
  if (!existsSync(target)) {
    throw new Error(`${file} imports unresolvable ${specifier}`);
  }
  return target;
};

/**
 * The local modules `file` imports, re-exports or loads with `import()`, in
 * source order. An SDK module that names the SDK package, or an `import()`
 * whose specifier is not a string literal, throws.
 */
const localImports = (
  file: string,
): { readonly target: string; readonly typeOnly: boolean }[] => {
  const source = ts.createSourceFile(
    file,
    readFileSync(file, "utf8"),
    ts.ScriptTarget.Latest,
    true,
  );
  const named = (specifier: string): boolean => {
    if (/^@al-ft\/midgard-sdk(?:\/|$)/u.test(specifier)) {
      throw new Error(`${file} imports its own package as ${specifier}`);
    }
    return specifier.startsWith(".");
  };
  const declared = source.statements
    .filter(
      (statement): statement is ts.ImportDeclaration | ts.ExportDeclaration =>
        (ts.isImportDeclaration(statement) ||
          ts.isExportDeclaration(statement)) &&
        statement.moduleSpecifier !== undefined &&
        ts.isStringLiteral(statement.moduleSpecifier) &&
        named(statement.moduleSpecifier.text),
    )
    .map((statement) => ({
      target: resolveLocal(
        file,
        (statement.moduleSpecifier as ts.StringLiteral).text,
      ),
      typeOnly: typeOnly(statement),
    }));
  const loaded = dynamicImports(source).flatMap((call) => {
    const [specifier] = call.arguments;
    if (
      specifier === undefined ||
      !ts.isStringLiteralLike(specifier) ||
      call.arguments.length > 2
    ) {
      throw new Error(
        `${file} has an import() the graph cannot follow: ${call.getText(source)}`,
      );
    }
    return named(specifier.text)
      ? [{ target: resolveLocal(file, specifier.text), typeOnly: false }]
      : [];
  });
  return [...declared, ...loaded];
};

/** The local modules `file` imports, re-exports or loads at run time. */
const runtimeImports = (file: string): string[] =>
  localImports(file)
    .filter((edge) => !edge.typeOnly)
    .map((edge) => edge.target);

/** Each module the entry loads at run time, with the module that loads it. */
const runtimeGraph = (entry: string): Map<string, string | undefined> => {
  const files = new Map<string, string | undefined>([[entry, undefined]]);
  const pending = [entry];
  for (let file = pending.shift(); file !== undefined; file = pending.shift()) {
    for (const target of runtimeImports(file)) {
      if (files.has(target)) continue;
      files.set(target, file);
      pending.push(target);
    }
  }
  return files;
};

const graphs = new Map(
  LAYERS.map(([subpath]) => [subpath, runtimeGraph(declaredEntry(subpath))]),
);

/** The lowest layer whose run-time graph loads `file`. */
const layerOf = (file: string): string | undefined =>
  LAYERS.find(([subpath]) => graphs.get(subpath)?.has(file))?.[0];

const sourceFiles = (directory: string): string[] =>
  readdirSync(directory, { withFileTypes: true }).flatMap((entry) =>
    entry.isDirectory()
      ? sourceFiles(join(directory, entry.name))
      : entry.name.endsWith(".ts")
        ? [join(directory, entry.name)]
        : [],
  );

/** The import chain from `subpath`'s entry to `file`. */
const chain = (subpath: string, file: string): string => {
  const graph = graphs.get(subpath);
  const path: string[] = [];
  for (
    let step: string | undefined = file;
    step !== undefined;
    step = graph?.get(step)
  ) {
    path.unshift(relative(packageRoot, step));
  }
  return path.join(" -> ");
};

/**
 * Each module a layer may not load, with the layer it belongs to: the root,
 * and the entry of every layer outside its `LAYERS` row together with the
 * modules that entry loads directly, unless a layer it may import loads them.
 */
const forbidden = (subpath: string, below: readonly string[]) => {
  const allowed = (file: string) =>
    below.some((layer) => graphs.get(layer)?.has(file));
  return new Map<string, string>([
    [declaredEntry("."), "."],
    ...LAYERS.filter(([other]) => other !== subpath && !below.includes(other))
      .flatMap(([other]) =>
        [declaredEntry(other), ...runtimeImports(declaredEntry(other))].map(
          (file) => [file, other] as const,
        ),
      )
      .filter(([file]) => !allowed(file)),
  ]);
};

const exportCache = new Map<string, Map<string, string>>();

/**
 * Each name `file` exports, value or type, with the declaration it resolves
 * to: `<module>#<name>`, the module package-relative or a package specifier.
 * A local export shadows an `export *`, as in TypeScript.
 */
const exportsOf = (file: string): Map<string, string> => {
  const cached = exportCache.get(file);
  if (cached !== undefined) return cached;
  const names = new Map<string, string>();
  exportCache.set(file, names);
  const source = ts.createSourceFile(
    file,
    readFileSync(file, "utf8"),
    ts.ScriptTarget.Latest,
    true,
  );
  const from = (specifier: string, name: string): string => {
    if (!specifier.startsWith(".")) return `${specifier}#${name}`;
    const origin = exportsOf(resolveLocal(file, specifier)).get(name);
    if (origin === undefined) {
      throw new Error(`${file}: ${specifier} exports no ${name}`);
    }
    return origin;
  };
  const imported = new Map<string, readonly [string, string]>();
  const stars: string[] = [];
  for (const statement of source.statements) {
    if (
      ts.isImportDeclaration(statement) &&
      ts.isStringLiteral(statement.moduleSpecifier) &&
      statement.importClause?.namedBindings !== undefined &&
      ts.isNamedImports(statement.importClause.namedBindings)
    ) {
      for (const element of statement.importClause.namedBindings.elements) {
        imported.set(element.name.text, [
          statement.moduleSpecifier.text,
          (element.propertyName ?? element.name).text,
        ]);
      }
    } else if (ts.isExportDeclaration(statement)) {
      const specifier =
        statement.moduleSpecifier !== undefined &&
        ts.isStringLiteral(statement.moduleSpecifier)
          ? statement.moduleSpecifier.text
          : undefined;
      const clause = statement.exportClause;
      if (clause === undefined && specifier !== undefined) {
        stars.push(specifier);
      } else if (clause !== undefined && ts.isNamedExports(clause)) {
        for (const element of clause.elements) {
          const name = (element.propertyName ?? element.name).text;
          const via = specifier === undefined ? imported.get(name) : undefined;
          names.set(
            element.name.text,
            specifier !== undefined
              ? from(specifier, name)
              : via !== undefined
                ? from(...via)
                : `${relative(packageRoot, file)}#${name}`,
          );
        }
      }
    } else if (
      ts.canHaveModifiers(statement) &&
      ts
        .getModifiers(statement)
        ?.some((modifier) => modifier.kind === ts.SyntaxKind.ExportKeyword)
    ) {
      const declared = ts.isVariableStatement(statement)
        ? statement.declarationList.declarations.map(
            (declaration) => declaration.name,
          )
        : [(statement as ts.DeclarationStatement).name];
      for (const name of declared) {
        if (name === undefined || !ts.isIdentifier(name)) {
          throw new Error(`${file}: unreadable export ${statement.getText()}`);
        }
        names.set(name.text, `${relative(packageRoot, file)}#${name.text}`);
      }
    }
  }
  for (const specifier of stars) {
    if (!specifier.startsWith(".")) {
      throw new Error(
        `${file}: cannot list the names of export * from ${specifier}`,
      );
    }
    for (const [name, origin] of exportsOf(resolveLocal(file, specifier))) {
      if (!names.has(name)) names.set(name, origin);
    }
  }
  return names;
};

/** Each name two layers export, with what to change. */
const sharedNames = (): string[] => {
  const exporters = new Map<string, { origin: string; layers: string[] }>();
  for (const [subpath] of LAYERS) {
    for (const [name, origin] of exportsOf(declaredEntry(subpath))) {
      const entry = exporters.get(name) ?? { origin, layers: [] };
      entry.layers.push(subpath);
      exporters.set(name, entry);
    }
  }
  return [...exporters]
    .filter(([, { layers }]) => layers.length > 1)
    .map(([name, { origin, layers }]) => {
      const declaring = origin.slice(0, origin.lastIndexOf("#"));
      const owner = declaring.startsWith("src/")
        ? (layerOf(resolve(packageRoot, declaring)) ?? "no layer")
        : "another package";
      return (
        `${name}: exported by ${layers.join(" and ")}; it is declared in ` +
        `${declaring}, loaded first by ${owner}. Keep the export in that layer ` +
        `and drop the re-export that brings it into the others`
      );
    })
    .sort();
};

describe("SDK layer subpaths", () => {
  it("root re-exports exactly the layer entries, lowest first", () => {
    expect(runtimeImports(declaredEntry("."))).toEqual(
      LAYERS.map(([subpath]) => declaredEntry(subpath)),
    );
  });

  it("every import() in the SDK has a literal specifier", () => {
    for (const file of sourceFiles(resolve(packageRoot, "src"))) {
      expect(() => localImports(file)).not.toThrow();
    }
  });

  it("no name, value or type, is exported by two layers", () => {
    expect(sharedNames()).toEqual([]);
  });

  it.each(LAYERS)("%s loads only the layers below it", (subpath, below) => {
    const graph = graphs.get(subpath) ?? new Map<string, string | undefined>();
    const higher = forbidden(subpath, below);
    const loaded = [...graph.keys()]
      .filter((file) => higher.has(file))
      .map((file) => `${higher.get(file)}: ${chain(subpath, file)}`)
      .sort();
    expect(loaded).toEqual([]);
  });
});
