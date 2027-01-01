// Run with node --test playground/parser.test.js. No packages are needed.
const test = require("node:test");
const assert = require("node:assert/strict");
const { readFileSync } = require("node:fs");
const { resolve } = require("node:path");
const Playground = require("./parser.js");
const Dependencies = require("./dependencies.js");
const ReplayDiff = require("./replay-diff.js");
const Editor = require("./editor.js");
const { Bindings } = require("./bindings.js");
const { choiceStep, tracks } = Playground;
const examples = require("./guided.json");
require("./engine.wasm.js");
const RustyLR = require("./engine.js");
const parse = (...args) => RustyLR.parse(...args);
const diagram = source => RustyLR.diagram(source);
const compareArithmetic = (source, input) => Playground.compareArithmetic(source, input, RustyLR);
const fixture = path => readFileSync(resolve(__dirname, "..", path), "utf8");

test("grammar line windows preserve UTF-16 offsets, blank lines and trailing newlines", () => {
  const source = "한😀\n\nZ\n";
  const positions = Editor.lineIndex(source);
  assert.deepEqual(positions, [0,4,5,7]);
  assert.deepEqual([0,3,4,5,6,7].map(i => Editor.lineAt(positions, i)), [0,0,1,2,2,3]);
  assert.deepEqual(Editor.lineIndex(""), [0]);
  const long = "A\n".repeat(20000), starts = Editor.lineIndex(long);
  const view = Editor.windowFor(starts, long.length, 19990 * 26, 260, 26);
  assert.equal(view.last, starts.length);
  assert.equal(view.to, long.length);
  assert.ok(view.first < 19990 && view.last - view.first < 40);
});

test("declaration spans skip Rust text and refer to exact UTF-8 source positions", async () => {
  const source = '// 😀\nconst SAMPLE:&str = "%token fake text;"; %%\n' +
    '%tokentype Tok; %token id Tok::Id;\n%start 문법;\n문법: id { "%start bad;" };';
  const sites = await RustyLR.outline(source);
  const offsets = Bindings.offsets(source);
  assert.deepEqual(sites.map(s => [s.kind, source.slice(...offsets(...s.range))]),
    [["%start", "문법"], ["Rule", "문법"], ["%token", "id"]]);
  for (const file of ["rusty_lr_parser/src/parser/parser.rustylr", "example/calculator/src/parser.rustylr"]) {
    const grammar = fixture(file), positions = Bindings.offsets(grammar);
    const rows = await RustyLR.outline(grammar);
    assert.ok(rows.some(s => s.kind === "%start"));
    for (const row of rows) assert.equal(grammar.slice(...positions(...row.range)), row.name);
  }
});

test("Reset compares normalized line endings and the original start rule", () => {
  const entry = {grammar:"A\r\nB", input:"x\r\ny", defaultStart:"A"};
  const original = {grammar:"A\nB", input:"x\ny", start:"A"};
  assert.equal(Editor.modified(entry, original), false);
  assert.equal(Editor.modified(entry, {...original, start:"B"}), true);
  assert.equal(Editor.modified(entry, {...original, input:""}), true);
  assert.equal(Editor.modified(entry, {...original, grammar:"A"}), true);
});

async function roots(grammar, input) {
  const { steps, branches } = await parse(grammar, input);
  return branches.filter(b => b.accepted).map(({ end }) => {
    assert.equal(steps[end].pos, [...input].length);
    assert.equal(steps[end].stack.length, 1);
    return steps[end].stack[0];
  });
}

test("arithmetic reduces before shifting and exposes both groupings", async () => {
  const { grammar, input } = examples[0];
  const trees = await roots(grammar, input);
  assert.deepEqual(trees.map(t => t.children[1].label), ["*", "+"]);
  const [sum, , four] = trees[0].children;
  assert.deepEqual([sum.from, sum.to, four.from, four.to], [0, 3, 4, 5]);
  assert.deepEqual(sum.children.map(c => c.label), ["Expr", "+", "Expr"]);
  assert.equal((await roots(examples[2].grammar, input)).length, 1);
  assert.equal((await roots(examples[2].grammar, input))[0].children[1].label, "+");
  assert.equal((await roots(grammar, "2+")).length, 0);
});

test("Feed includes reductions and splits, then stops at one shift or a branch boundary", async () => {
  async function replay({ grammar, input }) {
    const { steps } = await parse(grammar, input);
    const groups = [];
    for (let i = 0; i < steps.length - 1;) {
      const end = Playground.feedTarget(steps, i);
      assert.ok(end > i && end < steps.length);
      groups.push(steps.slice(i + 1, end + 1).map(s => s.type).join(" "));
      i = end;
    }
    assert.equal(Playground.feedTarget(steps, steps.length - 1), steps.length - 1);
    return groups;
  }
  assert.deepEqual(await replay(examples[0]), [
    "shift", "reduce shift", "shift", "reduce fork reduce shift", "shift",
    "reduce reduce accept", "restore", "shift", "shift", "reduce reduce reduce accept",
  ]);
  assert.deepEqual(await replay(examples[1]), [
    "shift", "fork reduce shift", "reject", "restore", "reduce shift", "shift", "reduce accept",
  ]);
  assert.deepEqual(await replay({ grammar: "%start Empty; Empty: ;", input: "" }), ["reduce accept"]);
});

test("branch comparison follows the actual lookahead across a restore", async () => {
  const grammar = fixture("example/diagnostics/multiple.rustylr");
  for (const [input, targets] of [["2pbcy", [7, 11]], ["2pbcx", [6, 15]], ["2pbcz", [7, 12]], ["2pbc", [7, 12]]]) {
    const trace = await parse(grammar, input);
    assert.deepEqual(Playground.compareBranches(trace), {pos: 4, targets, shared: 1});
    assert.deepEqual(targets.map(i => trace.steps[i].expected), [["'x'"], ["'y'"]]);
    assert.deepEqual(targets.map(i => {
      const [id, dot] = trace.single_items[trace.steps[i].state];
      const {lhs, rhs} = trace.rules[id];
      return [lhs, rhs[0], rhs[dot]];
    }), [["Short", "A", "'x'"], ["Short", "B", "'y'"]]);
    const ok = input.endsWith("x") || input.endsWith("y");
    assert.deepEqual(Playground.outcome(trace), ok ? {label:"Syntax accepted", kind:"good", count:1} :
      {label:"Syntax rejected", kind:"bad", count:0});
  }
  const both = await parse(grammar, "1n+n+n");
  assert.equal(Playground.compareBranches(both), undefined);
  assert.equal(Playground.outcome(both).count, 2);
  assert.equal(Playground.compareBranches(await parse(examples[0].grammar, "1+2+3+4")), undefined);
});

test("the first different choice depends on both selected paths", async () => {
  const trace = await parse(examples[0].grammar, "1+2+3+4+5+6");
  assert.equal(trace.branches.length, 42);
  assert.deepEqual(Playground.divergence(trace, 0, 1), {fork:21, choices:[0, 1]});
  assert.deepEqual(Playground.divergence(trace, 41, 0), {fork:6, choices:[1, 0]});
  assert.deepEqual(Playground.divergence(trace, 1, 2), {fork:16, choices:[0, 1]});
  assert.equal(Playground.divergence(trace, 1, 1), undefined);
  assert.equal(Playground.compareBranches(trace, [0, 41]), undefined);
});

test("pinned paths use actual branch IDs and compare the same token", async () => {
  const trace = await parse("%start S; S: A 'b' 'x' | B 'b' 'y' | C 'b' 'z'; A:'a'; B:'a'; C:'a';", "abz");
  assert.deepEqual(Playground.compareBranches(trace, [1, 2]), {pos:2, targets:[9, 12], shared:0});
  assert.deepEqual(Playground.compareBranches(trace, [2, 0]), {pos:2, targets:[12, 5], shared:0});
  assert.deepEqual(Playground.compareBranches(trace, [0, 1]), {pos:2, targets:[5, 9], shared:0});
  assert.equal(Playground.compareBranches(trace, [0, 0]), undefined);
});

test("nearby timeline marks combine without losing breakpoints or filtering events", () => {
  const steps = Array.from({length:101}, (_, state) => ({state, type:"shift"}));
  steps[24].type = "fork";
  steps[26].type = "restore";
  steps[90].resume = true;
  const stops = new Set([25]);
  const marks = Playground.timelineMarks(steps, stops, 120);
  assert.deepEqual(marks, [{kind:"break", position:.25, count:3}, {kind:"resume", position:.9, count:1}]);
  assert.equal(Playground.timelineMarks(steps, stops, 3000).length, 4);
  assert.equal(Playground.timelineMarks(steps, stops, 0)[0].count, 4);
  assert.equal(Playground.eventKind(steps[90]), "recovery");
  assert.equal(Playground.eventKind({type:"recovery", phase:"hold"}), "recovery");
  assert.deepEqual([0, 24, 25, 26].map(i => Playground.nextEvent(steps, i, stops)), [24, 25, 26, 90]);
});

test("Next event stops at splits, results, restores and state breakpoints", async () => {
  const {steps} = await parse(fixture("example/diagnostics/multiple.rustylr"), "2pbcy");
  const next = i => Playground.nextEvent(steps, i, new Set());
  assert.deepEqual([0, 3, 7, 8, 15].map(next), [3, 7, 8, 15, 15]);
  assert.equal(Playground.nextEvent(steps, 3, new Set([steps[5].state])), 5);
});

test("grammar lines, token positions and trace limits offer distinct fixes", async () => {
  const problem = (source, input) => parse(source, input).then(
    () => assert.fail("Expected the parser to report a problem"),
    error => Playground.problem(error.message));
  assert.deepEqual(await problem("%start S;\nS: Missing;", ""), {label:"Grammar error", line:2});
  assert.deepEqual(await problem(fixture("example/calculator/src/parser.rustylr"), "num + num"),
    {label:"Input error", input:true, token:1});
  assert.deepEqual(await problem(examples[0].grammar, "1+2+3+4+5+6+7"),
    {label:"Trace limit reached", limit:true, input:true});
});

test("token replay follows a selected branch back through its own restores", async () => {
  const trace = await parse(examples[1].grammar, "aby");
  const failed = Playground.tokenRoute(trace, 0), matched = Playground.tokenRoute(trace, 1);
  assert.deepEqual(failed.targets, [1, 4, 5, 5]);
  assert.deepEqual(matched.targets, [1, 8, 9, 11]);
  assert.deepEqual(matched.indices, [0, 1, 2, 6, 7, 8, 9, 10, 11]);
  assert.equal(trace.steps[failed.targets[2]].type, "reject");
  assert.equal(trace.steps[matched.targets[3]].type, "accept");
});

test("token targets distinguish repeated positions, nested choices and empty input", async () => {
  for (const trace of [
    await parse(examples[0].grammar, "7+7+7+7"),
    await parse("%start S; S: A | B; A: ; B: ;", ""),
    await parse("%start S; S: 'a' 'b';", "aaab"),
    await parse("%start S; S: '🦀'+;", "🦀🦀"),
  ]) {
    for (const [n, branch] of trace.branches.entries()) {
      const { indices, targets } = Playground.tokenRoute(trace, n);
      const end = trace.steps[branch.end];
      assert.equal(indices[0], 0);
      assert.equal(indices.at(-1), branch.end);
      assert.equal(targets.length, trace.chars.length + 1);
      assert.equal(targets.at(-1), branch.end);
      const shifts = indices.filter(i => trace.steps[i].type === "shift");
      assert.deepEqual(shifts, targets.slice(0, end.pos));
      assert.ok(targets.slice(end.pos).every(i => i === branch.end));
      for (let i = 1; i < indices.length; i++) {
        const step = trace.steps[indices[i]];
        if (step.type === "restore") assert.equal(indices[i - 1], step.fork);
        else assert.equal(indices[i - 1], indices[i] - 1);
      }
    }
  }
});

test("arithmetic presets reparse both groupings and preserve the exact original grammar", async () => {
  const { grammar } = examples[0];
  for (const input of ["2+3*4", "1*2+3", "7+7+7", "9*9*0"]) {
    const [both, left, right] = await compareArithmetic(grammar, input);
    assert.equal(both.grammar, grammar);
    assert.deepEqual(both.trace, await parse(grammar, input));
    assert.deepEqual(both.trace.branches.map(b => b.accepted), [true, true]);
    for (const [i, option] of [left, right].entries()) {
      assert.equal(option.declaration, ["%left '+' '*';", "%right '+' '*';"][i]);
      assert.ok(option.grammar.includes(option.declaration));
      assert.equal((await compareArithmetic(option.grammar, input))[0].grammar, grammar);
      const { branches, steps } = option.trace;
      assert.deepEqual(branches.map(b => b.accepted), [true]);
      const [a, , b] = steps[branches[0].end].stack[0].children;
      assert.deepEqual([a.to, b.from], i ? [1, 2] : [3, 4]);
      assert.ok(!steps.some(s => s.type === "fork" || s.type === "restore"));
    }
  }
  for (const input of ["2+3", "2+3*4+5", "2+3*4\n", "2/3*4"]) {
    assert.deepEqual(await compareArithmetic(grammar, input), []);
  }
  for (const source of [grammar + " // edited", grammar + "\nOther : 'a';", examples[2].grammar]) {
    assert.deepEqual(await compareArithmetic(source, "2+3*4"), []);
  }
});

test("later levels bind tighter, equal levels use associativity and missing levels keep the split", async () => {
  const expr = "%start E; E : E '+' E | E '*' E | 'x';";
  const grammar = "%right '+'; %left '*'; " + expr;
  for (const input of ["x+x*x", "x*x+x"]) {
    const trees = await roots(grammar, input);
    assert.deepEqual(trees.map(t => t.children[1].label), ["+"]);
    assert.deepEqual((await roots("%left '*'; %right '+'; " + expr, input)).map(t => t.children[1].label), ["*"]);
    assert.equal((await roots("%left '+'; " + expr, input)).length, 2);
  }
  assert.equal((await roots(grammar, "x+x+x"))[0].children[0].to, 1);
  assert.equal((await roots(grammar, "x*x*x"))[0].children[0].to, 3);
  assert.equal((await roots("%right '🦀'; %start E; E: E '🦀' E | 'a';", "a🦀a🦀a"))[0].children[0].to, 1);
});

test("the rightmost declared terminal supplies precedence even before undeclared punctuation", async () => {
  const expr = "%start S; S: A '+' | 'a' 'b' 'c' '+'; A: 'a' 'b' 'c';";
  assert.deepEqual((await roots("%left 'a'; %left '+'; %left 'b'; " + expr, "abc+"))
    .map(t => t.children[0].label), ["A"]);
  assert.deepEqual((await roots("%left 'b'; %left '+'; %left 'a'; " + expr, "abc+"))
    .map(t => t.children[0].label), ["a"]);
});

test("a shift survives unless every competing reduction wins, preserving reduce/reduce choices", async () => {
  const expr = "%start S; S: A '+' | 'a' B '+' | 'a' '+'; A: 'a'; B: ;";
  const shapes = async source => (await roots(source + expr, "a+")).map(t => t.children.map(c => c.label).join(""));
  assert.deepEqual(await shapes("%left '+'; %left 'a'; "), ["A+", "aB+", "a+"]);
  assert.deepEqual(await shapes("%left 'a'; %left '+'; "), ["aB+", "a+"]);
  const tied = "%left 'a' '+'; %start S; S: A '+' | B '+' | 'a' '+'; A: 'a'; B: 'a';";
  assert.deepEqual((await roots(tied, "a+")).map(t => t.children[0].label), ["A", "B"]);
});

test("failed paths restore both the earlier stack and the input position", async () => {
  const { grammar, input } = examples[1];
  for (const [word, outcomes] of [[input, [false, true]], ["abx", [true, false]], ["ab", [false, false]]]) {
    const { steps, branches } = await parse(grammar, word);
    assert.deepEqual(branches.map(b => b.accepted), outcomes);
    const restore = steps[branches[1].start];
    assert.equal(restore.type, "restore");
    assert.equal(restore.pos, 1);
    assert.deepEqual(restore.stack, steps[restore.fork].stack);
    assert.deepEqual(restore.action, steps[restore.fork].actions[1]);
    assert.equal(steps[branches[1].start + 1].stack[0].label, "B");
    if (!outcomes[0]) {
      const reject = steps[branches[0].end];
      assert.equal(reject.pos, 2);
      assert.deepEqual(reject.expected, ["'x'"]);
    }
  }
});

test("EOF conflicts keep all reductions, including distinct paths with identical yields", async () => {
  const { grammar, input } = examples[4];
  assert.deepEqual((await roots(grammar, input)).map(t => t.children[0].label), ["Var", "Type", "Func"]);
  assert.equal((await roots("%start S; S : A A; A : | 'a';", "a")).length, 2);
  assert.equal((await roots("%start S; S : A | B; A : ; B : ;", "")).length, 2);
});

test("nullable productions and recursive lists consume exactly the supplied input", async () => {
  for (const input of ["", "()", examples[3].input]) {
    const [root] = await roots(examples[3].grammar, input);
    assert.deepEqual([root.from, root.to], [0, input.length]);
  }
  assert.deepEqual((await roots(examples[3].grammar, "(()")), []);
});

test("LR(1) lookahead distinguishes states with identical LR(0) cores", async () => {
  const grammar = "%start S; S: 'a' A 'd' | 'b' A 'e' | 'a' B 'e' | 'b' B 'd'; A: 'c'; B: 'c';";
  for (const word of ["acd", "ace", "bcd", "bce"]) {
    const { branches } = await parse(grammar, word);
    assert.deepEqual(branches.map(b => b.accepted), [true]);
  }
});

test("nested checkpoints enumerate every binary bracketing exactly once", async () => {
  const grammar = "%start S; S : S S | 'a';";
  function shape(node) {
    return node.children.length === 1 ? "a" : "(" + node.children.map(shape).join("") + ")";
  }
  // Independent enumeration by splitting the word at every internal boundary.
  function shapes(n) {
    if (n === 1) return ["a"];
    const result = [];
    for (let i = 1; i < n; i++)
      for (const left of shapes(i))
        for (const right of shapes(n - i)) result.push("(" + left + right + ")");
    return result;
  }
  for (let n = 1; n <= 6; n++) {
    const trees = await roots(grammar, "a".repeat(n));
    assert.deepEqual(trees.map(shape).sort(), shapes(n).sort());
  }
});

test("quoted punctuation, escapes, ranges and Unicode scalars are single characters", async () => {
  const grammar = "%start S; S : ['a'-'c'] ' ' '|' '\\'' '\\\\' '🦀' '$';";
  assert.equal((await roots(grammar, "c |'\\🦀$"))[0].to, 7);
  assert.deepEqual((await roots(grammar, "d |'\\🦀$")), []);
  assert.equal((await roots("%start S; S: 'a' '\\n' 'b';", "a\nb")).length, 1);
});

test("diagrams use source alternatives before range expansion or precedence decisions", async () => {
  const expected = await diagram(examples[0].grammar);
  assert.equal(expected.start, "Expr");
  assert.deepEqual([...expected.definitions], [["Expr", [
    ["Expr", "'+'", "Expr"], ["Expr", "'*'", "Expr"], ["['0'-'9']"],
  ]]]);
  for (const { grammar } of await compareArithmetic(examples[0].grammar, "2+3*4"))
    assert.deepEqual((await diagram(grammar)).definitions, expected.definitions);

  const name = "Long".repeat(160);
  const { start, definitions } = await diagram("%start " + name + "; constructor: '🦀';\n"
    + name + ": | constructor '|' [ 'a' - 'c' ] ['0'-'2'] '\\n' '\\'' '\\\\' | // empty\n;");
  assert.equal(start, name);
  assert.deepEqual([...definitions.keys()].sort(), [name, "constructor"]);
  assert.deepEqual(definitions.get(name), [[],
    ["constructor", "'|'", "[ 'a' - 'c' ]", "['0'-'2']", "'\\n'", "'\\''", "'\\\\'"], []]);
});

test("a loop preserves the side of the base and leaves nested references intact", async () => {
  const once = { paths: [["Term"]] };
  const loop = { paths: [[], ["'+'", "Term"]], repeat: true };
  const { definitions } = await diagram(examples[2].grammar);
  assert.deepEqual(tracks("Sum", definitions.get("Sum")), [once, loop]);
  assert.deepEqual(tracks("Sum", [["Term"], ["'+'", "Term", "Sum"]]), [loop, once]);
  assert.deepEqual(tracks("Sum", [["Sum", "'+'", "Term"], []]), [loop]);
  const nested = { paths: [[], ["'('", "Sum", "')'"]], repeat: true };
  assert.deepEqual(tracks("Sum", [["Sum", "'('", "Sum", "')'"], ["Term"]]), [once, nested]);
  const list = (await diagram(examples[3].grammar)).definitions.get("List");
  assert.deepEqual(tracks("List", list), [{ paths: [[], ["'('", "List", "')'"]], repeat: true }]);
  assert.deepEqual(list, [["'('", "List", "')'", "List"], []]);
});

test("nested, two-sided and multiple recursive alternatives stay explicit", () => {
  for (const paths of [
    [["'('", "S", "')'"], []],
    [["S", "'+'", "S"], ["'x'"]],
    [["'x'", "S"], ["S", "'y'"], []],
    [["'a'", "S"], ["'('", "S", "')'"]],
  ]) assert.deepEqual(tracks("S", paths), [{ paths }]);
});

test("syntax traces skip Rust actions and reject invalid grammars and oversized inputs", async () => {
  assert.equal((await roots("%start S; S: 'x' { panic!() };", "x")).length, 1);
  for (const source of [
    "S: 'a';", "%start S; S: X;", "%start S; S: S 'x';",
    "%start S; S: ['z'-'a'];", "%start S; S: 'x'", "%start S; %left; S: ;",
  ]) await assert.rejects(parse(source, ""));
  await assert.rejects(parse(examples[0].grammar, "0".repeat(257)));
  await assert.rejects(parse("%start S; S: S S | 'a';", "aaaaaaa"));
});

test("restored choices survive serialization and every step identifies its LR state", async () => {
  for (const { grammar, input } of examples) {
    const { steps } = await parse(grammar, input);
    for (const [i, step] of steps.entries()) {
      assert(Number.isInteger(step.state));
      assert(Number.isInteger(step.checkpoints));
      assert(Array.isArray(step.expected));
      if (step.type !== "fork") continue;
      assert.equal(choiceStep(steps, i, 0), i + 1);
      for (const [j, action] of step.actions.entries()) {
        if (!j) continue;
        const target = choiceStep(steps, i, j);
        assert(target > i);
        assert.equal(steps[target].fork, i);
        assert.deepEqual(steps[target].action, action);
      }
    }
    const state = await RustyLR.state(grammar, steps[0].state);
    assert(state.trim().length);
  }
});

test("a project grammar can use token names, bytes or a selected start", async () => {
  const source = fixture("example/calculator/src/parser.rustylr");
  const calculator = await parse(source, "num plus num");
  assert.equal(calculator.mode, "tokens");
  assert.deepEqual(calculator.chars, ["num", "plus", "num"]);
  assert(calculator.branches.some(b => b.accepted));
  const bytes = await parse(fixture("example/no_std/src/readings.rustylr"), "7;");
  assert.equal(bytes.mode, "u8");
  assert(bytes.branches.some(b => b.accepted));

  const grammar = "%%\n%tokentype char; %start A; %start B; A: 'a'; B: 'b';";
  const model = await diagram(grammar);
  assert.deepEqual(model.starts, ["A", "B"]);
  await assert.rejects(parse(grammar, "b"));
  const trace = await parse(grammar, "b", "B");
  assert.equal(trace.start, "B");
  assert(trace.branches[0].accepted);
  assert(!(await parse(grammar, "b", "A")).branches[0].accepted);
});

test("file diagrams keep pattern structure and ignore Rust punctuation", async () => {
  const source = 'const S: &str = r#"%% | ; }"#;\n%%\n%tokentype char; %start Args;\n'
    + "Args(Vec<char>): '('! values=$sep(Item, ',', *, trailing) ')'! { values };\n"
    + "Item(char): c=['a'-'z'] { /* ; /* | */ */ let _ = \"};|\"; c } | 'x' {{ 'y' }};";
  const { start, definitions, sources } = await diagram(source);
  assert.equal(start, "Args");
  assert.deepEqual([...definitions.keys()].sort(), ["Args", "Item"]);
  assert.equal(definitions.get("Item").length, 2);
  assert.equal(definitions.get("Args")[0].length, 3);
  assert.match(JSON.stringify(definitions.get("Args")), /Item/);
  assert(!sources.get("Item").join(" ").includes("let _"));
  const large = await diagram(fixture("benchmark/grammars/large_dsl_sparse.rustylr"));
  assert(large.definitions.has("SelectStmt"));
  assert(large.definitions.has(large.start));
  const bootstrap = await diagram(fixture("rusty_lr_parser/src/parser/parser.rustylr"));
  assert(bootstrap.definitions.has("Pattern"));
});

test("the graph preserves individual written sites, including repeated and unused calls", async () => {
  const source = "const MARK: &str = \"%%\";\r\n%%\r\n%tokentype char;\r\n%start Root;\r\n"
    + "Root: ignored=Root{0} ('🦀' /* Item */ Item | Item) Item { panic!() };\r\nItem: 'x';";
  const model = await diagram(await Playground.readFile([new File([source], "project.rustylr")]));
  const graph = Dependencies.graph(model);
  const [rhs] = model.sources.get("Root");
  const [sites] = model.dependencies.references[0];
  assert.deepEqual(sites.map(site => [rhs.slice(site.start, site.end), site.left]),
    [["Root", null], ["Item", false], ["Item", true], ["Item", false]]);
  assert.deepEqual(graph.names, ["Root", "Item"]);
  assert.deepEqual(graph.edges, [{ from: 0, to: 1, corner: true, recursive: false, leftRecursive: false }]);
  assert.equal(graph.calls.out[0].has(0), false);
});

test("left recursion needs a cycle of left corners, allowing nullable prefixes", async () => {
  for (const [prefix, nullable] of [["", true], ["'q'", false]]) {
    const model = await diagram("%start A; A: N B | 'a'; N: " + prefix + "; B: A 'x' | 'b';");
    const graph = Dependencies.graph(model);
    assert.equal(model.dependencies.nullable[1], nullable);
    const view = Dependencies.view(graph, 0, 0, "path");
    assert.deepEqual(view.cycle, [0, 2, 0]);
    assert.deepEqual(view.leftCycle, nullable ? [0, 2, 0] : []);
    assert.equal(graph.edges.filter(e => e.leftRecursive).length, nullable ? 2 : 0);
  }
  const model = await diagram("%start A; A: A '+' A | 'x';");
  assert.deepEqual(model.dependencies.references[0][0].map(s => s.left), [true, false]);
  const graph = Dependencies.graph(model);
  assert.equal(graph.edges[0].leftRecursive, true);
  assert.deepEqual(Dependencies.view(graph, 0, 0, "path").cycle, []);
});

test("a file can use several starts, a nonterminal separator and unreachable rules", async () => {
  const model = await diagram("%start First; %start Second; First: 'f'; Second: $sep(Item, Sep, *); "
    + "Item: 'i'; Sep: ','; constructor: 'c';");
  const graph = Dependencies.graph(model);
  assert.deepEqual([...graph.calls.out[1]], [2, 3]);
  assert.deepEqual([...graph.left.out[1]], [2]);
  assert.deepEqual(Dependencies.view(graph, 0, 2, "path").route, []);
  assert.deepEqual(Dependencies.view(graph, 1, 2, "path").route, [1, 2]);
  assert.deepEqual([...Dependencies.view(graph, 1, 4, "path").nodes], [4]);
  assert.equal(Dependencies.view(graph, 1, 4, "all").nodes.size, 5);
  assert.equal(graph.calls.out[1].has(1), false);
  assert(model.dependencies.helpers.some((h, i) => h.children.includes(i)));
});

test("source graph views retain the measured JSON, bootstrap and DSL cycles", async () => {
  for (const [file, selected, nodes, edges, folded, left] of [
    ["example/json/src/parser.rustylr", "Value", 22, 33, 16, 0],
    ["rusty_lr_parser/src/parser/parser.rustylr", "Grammar", 18, 23, 17, 4],
    ["benchmark/grammars/large_dsl_sparse.rustylr", "Expr", 39, 65, 32, 3],
  ]) {
    const model = await diagram(fixture(file));
    const graph = Dependencies.graph(model);
    const start = graph.names.indexOf(model.start), id = graph.names.indexOf(selected);
    assert.equal(graph.names.length, nodes);
    assert.equal(graph.edges.length, edges);
    assert.equal(graph.edges.filter(e => e.leftRecursive).length, left);
    for (const [from, alternatives] of model.dependencies.references.entries()) {
      const labels = model.sources.get(graph.names[from]);
      for (const [i, sites] of alternatives.entries())
        for (const site of sites) assert.equal(labels[i].slice(site.start, site.end), graph.names[site.target]);
    }
    for (const mode of ["path", "near", "all", "fold", "left"]) {
      const view = Dependencies.view(graph, start, id, mode);
      const layout = Dependencies.layout(view, 140);
      assert.equal(layout.points.size, view.nodes.size);
      assert.equal(new Set([...layout.points.values()].map(p => p.x + "," + p.y)).size, view.nodes.size);
      assert(view.nodes.has(view.selected));
      assert(view.cycle.length > 2);
      for (const edge of view.edges) {
        assert(!/NaN|undefined/.test(layout.line(edge)));
        if (mode === "near") assert(edge.from === id || edge.to === id);
        if (mode === "fold") assert.notEqual(edge.from, edge.to);
        if (mode === "left") assert(graph.left.out[edge.from].has(edge.to));
      }
      if (mode === "fold") assert.equal(view.nodes.size, folded);
      if (mode === "path") {
        assert.equal(view.nodes.size, selected === "Grammar" ? 7 : 8);
        assert(view.route.every(n => view.nodes.has(n)));
        assert(view.members.every(n => view.nodes.has(n)));
      }
    }
  }
});

test("file picker and drops accept exactly one bounded UTF-8 grammar", async () => {
  const source = fixture("example/json/src/parser.rustylr");
  const file = new File(["\uFEFF" + source], "JSON.RUSTYLR");
  assert.equal(await Playground.readFile([file]), source);
  for (const files of [[], [file, file], [new File([source], "other.txt")]])
    await assert.rejects(Playground.readFile(files), /one .rustylr file/);
  await assert.rejects(Playground.readFile([new File([new Uint8Array([0xff])], "a.rustylr")]), /UTF-8/);
  const oversized = new File([new Uint8Array(1024 * 1024 + 1)], "big.rustylr");
  await assert.rejects(Playground.readFile([oversized]), /1 MiB/);
});

test("grammar downloads preserve line endings without interpreting Rust text", () => {
  const original = "// </script>\r\n%start S;\r\nS: 'λ';\r\n";
  const normalized = original.replaceAll("\r\n", "\n");
  assert.equal(Playground.downloadText(original, normalized), original);
  assert.equal(Playground.downloadText(original, normalized + "// new\n"), original + "// new\r\n");
  assert.equal(Playground.downloadText("", normalized), normalized);
});

test("grammar analysis exposes state numbers and precedence decisions before parsing", async () => {
  const report = await RustyLR.analyze(examples[0].grammar);
  assert.equal(report.algorithm, "LR(1)");
  assert(report.diagnostics.some(d => d.level === "warning" && d.line > 0 && d.message.includes("Shift/Reduce")));
  assert((await RustyLR.state(examples[0].grammar, report.states - 1)).startsWith("State "));
  await assert.rejects(RustyLR.state(examples[0].grammar, report.states));
  const calculator = await RustyLR.analyze(fixture("example/calculator/src/parser.rustylr"));
  assert.equal(calculator.algorithm, "LR(1)");
  assert(calculator.diagnostics.some(d => d.message.includes("resolved")));
  await assert.rejects(RustyLR.analyze("%start S; S: Missing;"));
});

test("a retired directive warns without changing the table", async () => {
  const grammar = fixture("example/diagnostics/context-priority.rustylr");
  const plain = await RustyLR.analyze(grammar);
  const legacy = await RustyLR.analyze(grammar.replace("%%", "%%\n%lalr;"));
  assert.equal(legacy.algorithm, plain.algorithm);
  assert.equal(legacy.states, plain.states);
  assert.equal(legacy.diagnostics.filter(d => d.level === "warning" && d.message.includes("%lalr")).length, 1);
  assert.equal(plain.diagnostics.filter(d => d.level === "warning").length, 0);
});

test("state views preserve LR item positions, transitions and the exact generator listing", async () => {
  const grammar = "%start S; S: | 'a';";
  for (const analysis of [false, true]) {
    const row = await RustyLR.stateView(grammar, 1, "none", analysis);
    assert.equal(row.raw, await RustyLR.state(grammar, 1, "none", analysis));
    const empty = row.items.find(item => !item.rhs.length);
    assert.equal(empty.dot, 0);
    assert.equal(empty.source, "S");
    assert.equal(row.items.find(i => i.rhs.includes("eof")).source, null);
    assert.equal(row.cells.find(c => c.key === "eof").reductions[0].id, empty.id);
    for (const edge of [row.cells.find(c => c.shift).shift, ...row.gotos]) {
      const next = await RustyLR.stateView(grammar, edge.target, "none", analysis);
      assert.ok(next.from.includes(1));
    }
    assert.deepEqual(row.from, [0]);
    await assert.rejects(RustyLR.stateView(grammar, 10000, "none", analysis), /does not exist/);
  }
  const chain = "%start S; S: 'a' 'b' 'c' 'd' 'e' 'f';";
  const row = await RustyLR.stateView(chain, 2, "balanced");
  assert.equal(row.raw, await RustyLR.state(chain, 2, "balanced"));
  assert.match(row.chain.symbol, /'b' .* 'f'/);
  const target = await RustyLR.stateView(chain, row.chain.target, "balanced");
  assert.ok(target.from.includes(2));
  const raw = await RustyLR.stateView(chain, 2, "balanced", true);
  assert.equal(raw.chain, null);
  assert.ok(raw.cells.some(c => c.shift?.symbol === "'b'"));
});

test("Context includes all arrivals at a prefix regardless of the remaining input", async () => {
  const { grammar } = examples[1];
  for (const input of ["ab", "abx", "aby", "abz"]) {
    const { steps, contexts } = await parse(grammar, input);
    assert.deepEqual(contexts[0], { steps: [0], expected: ["'a'"] });
    assert.deepEqual(contexts[1], { steps: [1], expected: ["'b'"] });
    const prefix = contexts[2];
    assert.deepEqual(prefix.expected, ["'x'", "'y'"]);
    const paths = prefix.steps.map(i => steps[i]);
    assert.deepEqual(paths.map(s => s.expected), [["'x'"], ["'y'"]]);
    assert.deepEqual(paths.map(s => s.stack[0].label), ["A", "B"]);
    assert.equal(steps[paths[0].restores[0]].type, "restore");
    assert.deepEqual(paths[1].restores, []);
  }
  const empty = await parse("%start S; S: | 'a';", "");
  assert.deepEqual(empty.contexts[0].steps, [0]);
  assert.deepEqual(new Set(empty.contexts[0].expected), new Set(["'a'", "eof"]));
  const stopped = await parse(grammar, "zbx");
  assert.equal(stopped.contexts.length, 1);
});

test("Context keeps duplicate paths and links to the next choice of each live fork", async () => {
  const source = "%start S; S: A A; A: B | C | D; B: 'x'; C: 'x'; D: 'x';";
  const { steps, contexts, branches } = await parse(source, "xx");
  assert.equal(branches.length, 9);
  assert.equal(contexts[2].steps.length, 3);
  assert.deepEqual(contexts[2].expected, ["eof"]);
  assert.ok(steps.some(s => s.checkpoints === 2));
  for (const [i, row] of steps.entries()) {
    assert.equal(row.branch, branches.findIndex(b => i <= b.end));
    assert.equal(row.restores.length, row.checkpoints);
    const forks = new Set();
    for (const at of row.restores) {
      assert.ok(at > i);
      const next = steps[at];
      assert.equal(next.type, "restore");
      assert.ok(next.fork <= i && !forks.has(next.fork));
      assert.equal(at, steps.findIndex((s, j) => j > i && s.type === "restore" && s.fork === next.fork));
      forks.add(next.fork);
    }
    if (row.restores.length) assert.equal(row.restores[0], steps.findIndex((s, j) => j > i && s.type === "restore" && s.fork <= i));
  }
});

test("diagram targets include every written shift source and stay out of plain reports", async () => {
  const source = "%start S; S: A | B | C 'x'; A: 'a' 'x'; B: 'a' 'x' 'b'; C: 'a';";
  const {diagnostics} = await RustyLR.analyze(source, "none", true);
  const actions = diagnostics.flatMap(d => [...d.lookahead ?? [], ...d.conflict?.ambiguous ?? []])
    .flatMap(pair => pair.actions);
  assert.deepEqual(actions.find(a => a.label === "Shift").sources, ["A","B"]);
  assert.deepEqual(actions.find(a => a.label === "Reduce C").sources, ["C"]);
  assert.doesNotMatch(JSON.stringify(await RustyLR.analyze(source, "none")), /"sources":/);
});

test("diagram links follow written declarations for aliases, Unicode and helpers", async () => {
  const source = "// 😀\n%start 단어; 단어: alias=Letter+; Letter: 'x';";
  for (const level of ["none","balanced"]) {
    const trace = await parse(source, "xx", "단어", level);
    const model = Bindings.model(trace, source, "xx");
    const names = new Set();
    function check(node) {
      const rule = model.declaration(node);
      if (!node.children || Bindings.origin(trace,node)?.generated) assert.equal(rule, undefined);
      if (rule) names.add(rule);
      node.children?.forEach(check);
    }
    check(trace.steps.at(-1).stack[0]);
    assert.ok(names.has("단어"));
    assert.ok(!names.has("alias"));
    assert.ok([...names].every(n => n === "단어" || n === "Letter"));
  }
});

test("Optimization groups competing actions with their own table's state numbers", async () => {
  const { grammar } = examples[0];
  const report = await RustyLR.optimization(grammar);
  assert.equal(report.level, "balanced");
  assert.equal(report.before.conflicts, 4);
  assert.equal(report.before.states, (await RustyLR.analyze(grammar)).states);
  for (const side of ["before", "after"]) {
    const states = report.decisions.flatMap(d => d[side]);
    assert.equal(states.length, report[side].conflicts);
    assert.ok(states.every(s => s >= 0 && s < report[side].states));
  }
  assert.ok(report.decisions.some(d => d.lookahead === "'*'" &&
    d.actions[0] === "reduce Expr -> Expr '+' Expr" && d.actions[1] === "shift"));
  assert.equal(report.rules.reduce((count, r) => count + r.after - r.before, 0),
    report.after.rules - report.before.rules);
  const repeated = await RustyLR.optimization("%start S; S: 'a' | 'a';");
  assert.deepEqual(repeated.decisions[0].actions, ["reduce S -> 'a'", "reduce S -> 'a'"]);
  await assert.rejects(RustyLR.optimization(grammar, "unknown"));
  await assert.rejects(RustyLR.state(grammar, report.after.states, report.level), /does not exist/);
});

test("a held frame and an inserted event do not multiply subsequent differences", () => {
  const start = {kind:"Start", pos:0};
  const fork = pos => ({kind:"Fork", pos, detail:"2 choices", checkpoints:1});
  const restore = {kind:"Restore", pos:1, checkpoints:0, detail:"Step 3 · Choice 2"};
  const end = {kind:"Reject", pos:3};
  const data = {
    before:{level:"none", steps:[start, fork(0), fork(1), restore, end]},
    after:{level:"speed", steps:[start, fork(1), {...restore, detail:"Step 2 · Choice 2"}, end]},
    frames:[[0,0],[1,0],[2,1],[3,1],[3,2],[4,3]],
  };
  assert.deepEqual(ReplayDiff.compare(data), {
    actions:[], search:[{reason:"Unpaired Fork on none", frames:[1,undefined]}], outcomes:[],
  });
  data.before.steps[1] = {kind:"Restore", pos:2};
  data.before.steps[2] = {kind:"Fork", pos:2, detail:"3 choices", checkpoints:1};
  data.after.steps[1] = data.before.steps[1];
  data.after.steps[2].checkpoints = 1;
  data.after.steps[3] = {kind:"Accept", pos:3};
  const diff = ReplayDiff.compare(data);
  assert.deepEqual(diff.search.map(change => change.frames), [[2,undefined],[3,4]]);
  assert.deepEqual(diff.outcomes, [{reason:"Reject / Accept", frames:[5,5]}]);
});

test("replay differences keep the same-table tree check separate from presentation", async () => {
  const source = "%start S; S: $sep('a', ',', +);", input = "a,a,a";
  const replay = await RustyLR.replay(source, input);
  const {actions, search, outcomes} = ReplayDiff.compare(replay);
  assert.ok(actions.length > 0);
  assert.deepEqual([search, outcomes], [[],[]]);
  const trace = await parse(source, input, replay.start, replay.after.level);
  trace.recovery = false;
  const matches = () => ReplayDiff.matches(trace, replay.start, replay.after, 0);
  assert.ok(matches());
  trace.recovery = true;
  assert.ok(!matches());
  trace.recovery = false;
  trace.steps.at(-1).state++;
  assert.ok(!matches());
});

test("paired playback rewinds offsets when a compressed chain rejects mid-token sequence", async () => {
  const source = "%start S; S: A 'b' 'c' 'd' 'x' | B 'b' 'c' 'd' 'y'; A: 'a' | 'f'; B: 'a' | 'g';";
  const { after } = await RustyLR.replay(source, "abcdy");
  const rewind = after.steps.findIndex(s => s.kind === "Restore");
  assert.equal(after.steps[rewind - 1].kind, "Reject");
  assert.equal(after.steps[rewind].pos, 1);
  assert.equal(after.steps[rewind].stack.length, 1);
  assert.equal(after.accepted, 1);
  assert.equal(after.restores, 1);
  const offsets = after.steps.filter(s => s.chain).map(s => s.chain[0]);
  assert.deepEqual(offsets, [1, 2, 3, 1, 2, 3, 4]);
});

test("folded shifts replace the list plus any separator in one operation", async () => {
  const { before, after } = await RustyLR.replay("%start S; S: $sep('a', ',', +);", "a,a,a");
  assert.equal(before.folds, 0);
  assert.equal(after.folds, 3);
  assert.equal(after.shifts, 5);
  assert.equal(after.accepted, 1);
  const folded = after.steps.filter(s => s.fold != null);
  assert.deepEqual(folded.map(s => s.pos), [1, 3, 5]);
  assert.ok(folded.every(s => s.kind === "Shift" && s.stack.length === 1 && s.detail.includes("Fold")));
  assert.equal(after.steps.at(-1).stack.length, 1);
});

test("paired input uses the same start, byte boundaries, limits and inert Rust policy", async () => {
  const source = String.raw`compile_error!("inert"); %%
    %tokentype u8; %start A; %start B;
    A: ; B: b"\xCE\xBB" { panic!("inert") };`;
  const { tokens, before, after } = await RustyLR.replay(source, "λ", "speed", "B");
  assert.deepEqual(tokens, ["0xCE", "0xBB"]);
  assert.equal(before.accepted, 1);
  assert.equal(after.accepted, 1);
  await assert.rejects(RustyLR.replay(source, "λ"), /choose --start/);
  await assert.rejects(RustyLR.replay(source, "λ", "none", "B"));
  await assert.rejects(RustyLR.replay("%start S; S: S S | 'a';", "aaaaaaa"), /64 branches/);
  await assert.rejects(RustyLR.replay("%start S; S: 'a'+;", "a".repeat(257)), /256 input/);
  const empty = await RustyLR.replay(source, "", "size", "A");
  assert.equal(empty.after.accepted, 1);
  assert.equal(empty.before.shifts, 0);
});

const batch = (source, input) => RustyLR.replay(source, input, "balanced", undefined, "batch");

test("suffix pruning respects the eight-token horizon, including compressed offsets", async () => {
  for (const n of [7, 8]) {
    const run = "'p' ".repeat(n);
    const source = "%start S; S: A 'b' " + run + "'x' | B 'b' " + run + "'y'; A: 'a' | 'f'; B: 'a' | 'g';";
    const { before, after } = await batch(source, "ab" + "p".repeat(n) + "y");
    assert.ok(after.steps.some(s => s.chain));
    for (const track of [before, after]) {
      assert.equal(track.accepted, 1);
      assert.equal(track.restores, n === 7 ? 0 : 1);
      assert.deepEqual(track.steps.filter(s => s.kind === "Prune").map(s => [s.pos, s.blocked_at]),
        n === 7 ? [[1, 9]] : []);
    }
  }
});

test("no invented EOF, no pruning every future path, and no preview in recovery grammars", async () => {
  const source = "%start S; S: A 'b' 'x' | 'a' 'b' 'y'; A: 'a';";
  for (const input of ["ab", "abz"]) {
    const { before } = await batch(source, input);
    assert.equal(before.pruned, 0);
    assert.equal(before.restores, 1);
    assert.equal(before.accepted, 0);
  }
  for (const [input, action] of [["abx", "Shift"], ["aby", "Reduce"]]) {
    const { before } = await batch(source, input);
    assert.ok(before.steps[2].detail.startsWith(action));
    assert.equal(before.pruned, 1);
    assert.equal(before.restores, 0);
    assert.equal(before.accepted, 1);
  }
  // Only the first path can accept EOF. Synthesizing it as a future
  // token would drop the second path before the caller requests acceptance.
  const boundary = await batch("%start S; S: A 'b' | B 'b' 'x'; A:'a'; B:'a';", "ab");
  assert.equal(boundary.before.accepted, 1);
  assert.equal(boundary.before.pruned, 0);
  assert.equal(boundary.before.restores, 1);
  const guarded = await batch(source.replace("'y';", "'y' | error;"), "aby");
  assert.equal(guarded.planning.window, 0);
  assert.equal(guarded.before.restores, 1);
  const merged = await batch("%merge S; " + source, "aby");
  assert.equal(merged.planning.merges, true);
  await assert.rejects(RustyLR.replay(source, "aby", "speed", undefined, "invalid"));
});

test("only the first live fork of a fresh token gets a preview", async () => {
  const nested = "%start S; S: A1 'b' 'x' | A2 'b' 'y' | B 'b' 'z'; A1:A; A2:A; A:'a'; B:'a';";
  const step = (await batch(nested, "aby")).before;
  assert.deepEqual(step.steps.map(s => s.kind),
    ["Start", "Shift", "Prune", "Reduce", "Fork", "Reduce", "Shift", "Reject", "Restore", "Reduce", "Shift", "Shift", "Reduce", "Accept"]);
  const shared = "%start S; S:A 'b' C 'd' 'x'|A 'b' D 'd' 'y'|B 'b' C 'd' 'x'|B 'b' D 'd' 'y'; A:'a'; B:'a'; C:'c'; D:'c';";
  const { before } = await batch(shared, "abcdy");
  assert.equal(before.accepted, 2);
  assert.deepEqual(before.steps.filter(s => s.kind === "Prune").map(s => s.pos), [3]);
  assert.deepEqual(before.steps.filter(s => s.kind === "Restore").map(s => s.pos), [1, 3]);
});

test("list folds keep the reduced stack and distinguish parse from parse_all", async () => {
  const { grammar, input } = examples.find(s => s.id === "guided/list-fold");
  const expected = { balanced: [9], speed: [9], size: [3, 6, 9] };
  for (const [level, positions] of Object.entries(expected)) {
    const full = (await RustyLR.replay(grammar, input, level)).after;
    for (const mode of ["incremental", "batch", "first"]) {
      const { before, after } = await RustyLR.replay(grammar, input, level, undefined, mode);
      assert.equal(before.folds, 0);
      const folds = after.steps.filter(s => s.kind === "Fold");
      const at = mode === "first" && level !== "size" ? [] : positions;
      assert.deepEqual(folds.map(s => s.pos), at);
      assert.equal(after.folds, folds.length);
      assert.deepEqual(after.steps.map(s => s.stack), full.steps.map(s => s.stack));
      assert.equal(after.reductions + folds.length, full.reductions);
      assert.deepEqual(folds.map(s => s.fold), at.map(pos => pos === 3 ? 2 : 3));
    }
  }
  const first = await RustyLR.replay(examples[0].grammar, "2+3*4", "speed", undefined, "first");
  assert.equal(first.before.accepted, 1);
  assert.equal(first.before.steps.at(-1).kind, "Accept");
  assert.equal(first.before.restores, 0);
});

test("separators, deep stacks and custom locations affect planned folds", async () => {
  const run = async (source, input, level = "size") =>
    (await RustyLR.replay(source, input, level, undefined, "batch")).after;
  const items = "Item: '(' 'a' ')';";
  const sep = await run("%start S; S: $sep(Item, ',', +); " + items, "(a),(a),(a)");
  assert.deepEqual(sep.steps.filter(s => s.kind === "Fold").map(s => [s.pos, s.stack.length]),
    [[3, 1], [7, 1], [11, 1]]);
  for (const n of [27, 28]) {
    const deep = await run("%start S; S: " + "'q' ".repeat(n) + "Item+; " + items, "q".repeat(n) + "(a)", "balanced");
    assert.equal(deep.folds, n === 27 ? 1 : 0);
  }
  const span = await run("%location custom::Span; %start S; S: Item+; " + items, "(a)(a)");
  // Read-only synthesized locations permit the same list folds as Range.
  assert.deepEqual(span.steps.filter(s => s.kind === "Fold").map(s => s.pos), [3, 6]);
  for (const body of ["S: Item+ | 'x' | 'x';", "S: Item+ | error;", "%merge S; S: Item+;"]) {
    const uncertain = await run("%start S; " + body + items, "(a)(a)");
    assert.equal(uncertain.folds, 0);
    assert.ok(uncertain.steps.some(s => s.detail.includes("fold unknown")));
  }
  const inert = await run("%start S; S(Vec<usize>): xs=Item+ {xs}; Item(usize): '(' 'a' ')' { panic!() };", "(a)(a)");
  assert.equal(inert.folds, 2);
});

test("the certificate inspector rejects obsolete, partial and oversized documents", async () => {
  const { grammar } = examples[0];
  for (const data of ["", "[]", '[["version",1]]', '[["version",2]]', '[["version",3]]', '[["version",4]]', '[["version",4],["generator",{}]]']) {
    await assert.rejects(RustyLR.certificate(grammar, data), /certificate|version|optimization flag|generator/i);
  }
  await assert.rejects(RustyLR.certificate(grammar, " ".repeat(4 * 1024 * 1024 + 1)), /4 MiB/);
});
