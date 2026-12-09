// Hold the grammars to their snapshots: each sample tokenized as VS Code tokenizes it, and written as its lines with the scopes of each token beneath the line it stands in. `--update` writes the snapshots anew.
const fs = require("node:fs");
const path = require("node:path");
const oniguruma = require("vscode-oniguruma");
const textmate = require("vscode-textmate");

const GRAMMARS = ["curios.tmLanguage.json", "curios-core.tmLanguage.json"];
const SCOPES = { ".crs": "source.curios", ".crsc": "source.curios.core" };
const TESTS = path.join(__dirname, "tests");

const registry = () => {
  const grammars = new Map(
    GRAMMARS.map((name) => {
      const file = path.join(__dirname, name);
      const grammar = textmate.parseRawGrammar(
        fs.readFileSync(file, "utf8"),
        file,
      );
      return [grammar.scopeName, grammar];
    }),
  );
  const wasm = fs.readFileSync(
    path.join(path.dirname(require.resolve("vscode-oniguruma")), "onig.wasm"),
  );
  return new textmate.Registry({
    onigLib: oniguruma.loadWASM(wasm.buffer).then(() => ({
      createOnigScanner: (patterns) => new oniguruma.OnigScanner(patterns),
      createOnigString: (text) => new oniguruma.OnigString(text),
    })),
    loadGrammar: async (scope) => grammars.get(scope) ?? null,
  });
};

const snapshot = (grammar, source) => {
  const lines = [];
  let stack = textmate.INITIAL;
  for (const line of source.split(/\r\n|\n/)) {
    const { tokens, ruleStack } = grammar.tokenizeLine(line, stack);
    stack = ruleStack;
    lines.push(`>${line}`);
    if (line.trim().length > 0) {
      for (const token of tokens) {
        const marks = "^".repeat(token.endIndex - token.startIndex);
        lines.push(
          `#${" ".repeat(token.startIndex)}${marks} ${token.scopes.join(" ")}`,
        );
      }
    }
  }
  return lines.join("\n");
};

const main = async () => {
  const update = process.argv.includes("--update");
  const grammars = registry();
  let moved = 0;
  for (const name of fs.readdirSync(TESTS).sort()) {
    const scope = SCOPES[path.extname(name)];
    if (scope === undefined) {
      continue;
    }
    const grammar = await grammars.loadGrammar(scope);
    const file = path.join(TESTS, name);
    const made = snapshot(grammar, fs.readFileSync(file, "utf8"));
    const kept = fs.existsSync(`${file}.snap`)
      ? fs.readFileSync(`${file}.snap`, "utf8")
      : undefined;
    if (made === kept) {
      console.log(`${name}: as its snapshot`);
    } else if (update) {
      fs.writeFileSync(`${file}.snap`, made);
      console.log(`${name}: snapshot written`);
    } else {
      moved += 1;
      console.error(`${name}: differs from its snapshot`);
    }
  }
  process.exitCode = moved === 0 ? 0 : 1;
};

main();
