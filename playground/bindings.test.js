// Run with node --test playground/bindings.test.js after building the WASM payload.
const test = require("node:test");
const assert = require("node:assert/strict");
const { Bindings, BindingExamples: examples } = require("./bindings.js");
require("./engine.wasm.js");
const engine = require("./engine.js");

async function run({ grammar, input, start }, level) {
  const trace = await engine.parse(grammar, input, start, level);
  const model = Bindings.model(trace, grammar, input);
  const roots = trace.branches.filter(b => b.accepted).map(b => trace.steps[b.end].stack[0]);
  const rows = roots.map(node => model.inspect(node).rows);
  const marks = (row, kind) => row.marks.filter(m => !kind || m.kind === kind).map(m => grammar.slice(...m.range));
  return { trace, roots, rows, marks, model };
}

const brief = rows => rows.map(r => [r.label, r.span, r.raw]);

test("the inspection request preserves every unoptimized node and DFS event", async () => {
  for (const { grammar: source, input } of [...examples, ...require("./guided.json")]) {
    const { origins, explicit_location, single_items, cells, classes, ...base } = await engine.raw({ op: "bindings", source, input });
    assert.equal(classes.length, base.chars.length);
    for (const [i, [, key]] of Object.entries(cells ?? {}))
      assert.equal(key, String(classes[base.steps[i].pos] ?? "eof"));
    assert.deepEqual(base, await engine.raw({ op: "parse", source, input }));
    assert.deepEqual(Object.keys(cells ?? {}).map(Number),
      base.steps.flatMap((s,i) => s.type === "fork" && s.on_error == null ? [i] : []));
    assert.equal(origins.length, base.rules.length);
    for (const [state, [id, dot]] of Object.entries(single_items ?? {})) {
      assert.ok(base.steps.some(step => step.state === Number(state)));
      assert.ok(dot >= 0 && dot <= base.rules[id].rhs.length);
    }
  }
});

test("Call links its exact operands, item nodes and tuple references", async () => {
  const { rows: [rows], roots: [call], model, marks, trace } = await run(examples[0]);
  assert.deepEqual(brief(rows), [
    ["name", "0..5", "hello"], ["args", "6..13", "foo,bar"], ["@$", "0..15", "hello(foo,bar);"],
  ]);
  const [name, args] = rows;
  assert.deepEqual(brief(args.items), [["args[0]", "6..9", "foo"], ["args[1]", "10..13", "bar"]]);
  assert.deepEqual(marks(name), ["name", "Word", "name"]);
  assert.deepEqual(marks(args), ["args", "$sep(Word, ',')", "args"]);
  assert.deepEqual(marks(args.items[1]), ["args", "Word", "args"]);
  assert.equal(trace.steps[call.step].type, "reduce");
  assert.equal(call.children[2], args.node);
  assert.equal(args.items[1].node.label, "Word");
  const letters = model.inspect(args.items[1].node).rows[0].items;
  assert.deepEqual(letters.map(x => x.raw), ["b", "a", "r"]);
  assert.deepEqual(brief(model.inspect(call, true).rows).map(r => r[0]), ["name", "@2", "args", "@4", "@5", "@$"]);
});

test("empty, trailing and nested lists retain delimiters only in the enclosing match", async () => {
  const empty = (await run(examples[1])).rows[0][1];
  assert.deepEqual([empty.span, empty.raw, empty.items, empty.range], ["6..6", "", [], [6, 6]]);
  const trailing = (await run(examples[7])).rows[0][1];
  assert.equal(trailing.raw, "foo,bar,");
  assert.equal(trailing.span, "6..14");
  assert.equal(trailing.items.at(-1).span, "10..13");
  const nested = (await run(examples[2])).rows[0][0];
  assert.deepEqual(nested.items.map(i => i.raw), ["a,bc", "d,ef", "g"]);
  assert.deepEqual(brief(nested.items[1].items), [["rows[1][0]", "5..6", "d"], ["rows[1][1]", "7..9", "ef"]]);
});

test("the two splits fork only on the first Unit and keep distinct spans", async () => {
  const { trace, roots, rows } = await run(examples[3]);
  // Only the first Unit can reduce before another x. The second can
  // reduce only at EOF, even though its LR core looks the same.
  assert.deepEqual(trace.steps.filter(s => s.type === "fork").map(s => s.pos), [1]);
  assert.deepEqual(trace.branches.map(b => b.accepted), [true, true]);
  assert.notEqual(roots[0].step, roots[1].step);
  assert.deepEqual(rows.map(row => row.map(r => r.span)), [["0..1", "1..3", "0..3"], ["0..2", "2..3", "0..3"]]);
  const distinct = await run({ grammar: "%start S; S: x='a' { x } | y='a' { y };", input: "a" });
  assert.deepEqual(distinct.rows.map(row => row[0].label), ["x", "y"]);
  assert.deepEqual(distinct.rows.map(row => distinct.marks(row[0], "ref")), [["x"], ["y"]]);
});

test("a rejected prefix keeps its bindings after restoring both successful splits", async () => {
  const { trace, model, rows } = await run({
    grammar: "%start Pair; Pair: Bad 'x' 'z' | left=Unit right=Unit; Bad: short='x'; Unit: 'x' | 'x' 'x';",
    input: "xxx",
  });
  assert.deepEqual(trace.branches.map(b => b.accepted), [false, true, true]);
  const failed = trace.steps[trace.branches[0].end];
  assert.deepEqual([failed.type, failed.pos, failed.stack[0].label], ["reject", 2, "Bad"]);
  assert.deepEqual(brief(model.inspect(failed.stack[0]).rows)[0], ["short", "0..1", "x"]);
  assert.deepEqual(rows.map(r => brief(r).slice(0, 2)), [
    [["left", "0..1", "x"], ["right", "1..3", "xx"]],
    [["left", "0..2", "xx"], ["right", "2..3", "x"]],
  ]);
});

test("grammar byte positions and input scalars both map into UTF-16", async () => {
  const source = examples[4];
  const { trace, rows: [[name, args, whole]], marks } = await run({ ...source, grammar: "// 🦀é\n" + source.grammar });
  assert.equal(trace.explicit_location, true);
  assert.deepEqual([name.span, name.range, name.raw], ["0..2", [0, 3], "🦀é"]);
  assert.deepEqual([args.span, args.range], ["3..6", [4, 7]]);
  assert.deepEqual(marks(args, "ref"), ["args"]);
  assert.equal(whole.span, "0..8");
  const bytes = (await run(examples[5])).rows[0];
  assert.deepEqual([bytes[0].range, bytes[0].raw, bytes[1].raw], [null, "0xC3", "0xA9"]);
  assert.deepEqual([bytes[3].range, bytes[3].raw, bytes[3].span], [[0, 2], "é!", "0..3"]);
});

test("named tokens keep input whitespace without inventing lexer spans", async () => {
  const words = (await run({ ...examples[6], input: "  word\t comma\u0085word  " })).rows[0][0];
  assert.equal(words.span, "0..3");
  assert.equal(words.raw, "word\t comma\u0085word");
  assert.deepEqual(words.items.map(i => i.span), ["0..1", "2..3"]);
});

test("only direct references are highlighted and the last binding wins", async () => {
  const { rows: [[first, second]], marks } = await run(examples[8]);
  assert.deepEqual(marks(first, "ref"), ["$1"]);
  assert.deepEqual(marks(second, "ref"), ["x"]);
  const raw = await run({ grammar: "%start S; S: x='a' r#x='b' { (x, @x, @1, @$, @0) };", input: "ab" });
  assert.deepEqual(raw.rows[0].map(r => raw.marks(r, "ref")), [["@1"], ["x", "@x"], ["@$", "@0"]]);
  for (const body of ["node.x", "let x = 1; x", 'format!("{x}")', "panic!()", "f(x)", "x + x"]) {
    const data = await run({ grammar: "%start S; S: x='a' { " + body + " };", input: "a" });
    assert.equal(data.model.inspect(data.roots[0]).written.partial, true);
    assert.deepEqual(data.marks(data.rows[0][0], "ref"), []);
  }
});

test("counted blocks and repeated identical symbols", async () => {
  const counted = await run({ grammar: "%start S; S: x='a'{1,12};", input: "aaaaaaaaaa" });
  assert.equal(counted.rows[0][0].items.length, 10);
  assert.equal(counted.rows[0][0].items[9].span, "9..10");
  const same = await run({ grammar: "%start S; S: xs=$sep('a','a');", input: "aaaaa" });
  assert.deepEqual(same.rows[0][0].items.map(i => i.span), ["0..1", "2..3", "4..5"]);
});

function list(pattern, input, rule = "A: 'a';") {
  return run({grammar: "%start S; S: xs=" + pattern + "; " + rule, input});
}

test("a valueless list links two distinct occurrences to the same source pattern", async () => {
  const { rows: [[xs]], marks } = await run(examples[9]);
  assert.equal(xs.untypedList, true);
  assert.equal(xs.raw, "a,a");
  assert.deepEqual(brief(xs.items), [["xs[0]", "0..1", "a"], ["xs[1]", "2..3", "a"]]);
  assert.notEqual(xs.items[0].node.step, xs.items[1].node.step);
  assert.deepEqual(marks(xs.items[1]), ["xs", "A"]);
  const located = await run({grammar: "%start S; S($location): xs=$sep(A, ',') { @xs }; A: 'a';", input: "a,a"});
  assert.deepEqual(located.marks(located.rows[0][0].items[1], "ref"), ["@xs"]);
  // Missing evidence must not be confused with an empty list.
  const broken = await run(examples[9]);
  const link = broken.trace.origins.find(o => o.list?.length === 2);
  delete link.list;
  const row = broken.model.inspect(broken.roots[0]).rows[0];
  assert.equal(row.items, null);
  assert.equal(Bindings.listText(broken.trace, row.node), null);
  assert.equal(Bindings.listChildren(broken.trace, row.node), row.node.children);
});

test("left and right recursion, discarded values and trailing separators agree", async () => {
  for (const pattern of ["$sep(A, ',')", "$sep(A, ',', +)", "$sep(A, ',', +?)",
                         "$sep(A, ',', *?)", "($sep(A, ','))!", "$sep(A!, ',')",
                         "$sep(A, ',', +, trailing)", "$sep(A, ',', trailing)"]) {
    const input = pattern.includes("trailing") ? "a,a,a," : "a,a,a";
    for (const rule of ["A: 'a';", "A(_): 'a';"]) {
      const { rows: [[xs]] } = await list(pattern, input, rule);
      assert.equal(xs.raw, input);
      assert.deepEqual(xs.items.map(r => r.span), ["0..1", "2..3", "4..5"], pattern + " " + rule);
    }
  }
  const { rows: [[same]] } = await list("$sep(A, A)", "aaaaa");
  assert.deepEqual(same.items.map(r => r.span), ["0..1", "2..3", "4..5"]);
  const { rows: [[multi]] } = await list("$sep(A, (',' ' '))", "a, a");
  assert.deepEqual(multi.items.map(r => r.span), ["0..1", "3..4"]);
});

test("an empty list and one or more zero-width items remain distinguishable", async () => {
  const { rows } = await run(examples[11]);
  assert.deepEqual(rows.map(([xs]) => xs.items.map(r => r.span)), [["0..0"], []]);
  const { rows: [[nullable]] } = await list("$sep(A, ',')", ",a,", "A: | 'a';");
  assert.deepEqual(nullable.items.map(r => r.span), ["0..0", "1..2", "3..3"]);
  const { rows: [[empty]] } = await list("A*", "");
  assert.deepEqual(empty.items, []);
});

test("untyped nested lists and embedded commas use actual item reductions", async () => {
  const { rows: [[xs]], model } = await run(examples[10]);
  assert.deepEqual(brief(xs.items), [["xs[0]", "0..6", "[ab,c]"], ["xs[1]", "7..12", "[d,e]"]]);
  const chars = model.inspect(xs.items[1].node).rows[0];
  assert.deepEqual(brief(chars.items), [["chars[0]", "8..9", "d"], ["chars[1]", "9..10", ","], ["chars[2]", "10..11", "e"]]);
  const { rows: [[nested]] } = await list("$sep($sep(A, ',', +), ';')", "a,a;a");
  assert.deepEqual(nested.items.map(r => r.items.map(i => i.span)), [["0..1", "2..3"], ["4..5"]]);
});

test("untyped repetitions, counted blocks and competing segmentations keep input order", async () => {
  for (const pattern of ["A+", "A*", "A+?", "A*?", "A{10}", "A{1,12}", "A{0,16}"]) {
    const { rows: [[xs]] } = await list(pattern, "aaaaaaaaaa");
    assert.deepEqual(xs.items.map(r => r.span), Array.from({length: 10}, (_, i) => i + ".." + (i + 1)));
  }
  const { rows } = await list("A+", "aaa", "A: 'a' | 'a' 'a';");
  assert.deepEqual(rows.map(([xs]) => xs.items.map(r => r.span)), [
    ["0..1", "1..2", "2..3"], ["0..1", "1..3"], ["0..2", "2..3"],
  ]);
});

test("an expanded optional sibling cannot shift a list onto the wrong child", async () => {
  const grammar = "%start E; E: 't' | '!'? E '&' xs=A+; A: 'a';";
  for (const input of ["t&aa", "!t&aa"]) {
    const { model, roots: [root] } = await run({ grammar, input });
    const { written, rows } = model.inspect(root, true);
    assert.equal(written.rewritten, true);
    assert.deepEqual(rows.map(r => r.label), ["E", "@3", "xs", "@$"]);
    assert.equal(rows[1].raw, "&");
    assert.deepEqual(rows[2].items.map(r => r.node.from), [input.length - 2, input.length - 1]);
  }
});

test("optional expansion preserves missing items without creating a node or a shift", async () => {
  const { rows: [[xs]], marks } = await run(examples[12]);
  assert.deepEqual(brief(xs.items), [["xs[0]", "0..1", "!"], ["xs[1]", "2..2", ""], ["xs[2]", "3..4", "!"]]);
  assert.equal(xs.items[1].node, null);
  assert.deepEqual(marks(xs.items[1]), ["xs", "A?"]);
  assert.equal(xs.items[2].node.label, "A");
  const ends = await run({...examples[12], input: ",!,"});
  assert.deepEqual(ends.rows[0][0].items.map(r => r.span), ["0..0", "1..2", "3..3"]);
  const separator = await run({
    grammar: "%start S; S: xs=$sep('a'!, A?) | E; E: 't' | A? E '&' E; A: '!';",
    input: "aa!a",
  });
  assert.deepEqual(separator.rows[0][0].items.map(r => r.span), ["0..1", "1..2", "3..4"]);
});

test("three identical normalized right-hand sides keep their original item ordinals", async () => {
  const { rows } = await run({
    grammar: "%start S; S: xs=(A?){3} | E; E: 't' | A? E '&' E; A: '!';",
    input: "!",
  });
  assert.deepEqual(rows.map(([xs]) => xs.items.map(item => item.span)), [
    ["0..1", "1..1", "1..1"],
    ["0..0", "0..1", "1..1"],
    ["0..0", "0..0", "0..1"],
  ]);
});

const optimized = ["balanced", "speed", "size"];
const signature = rows => rows.map(r => [r.label, r.span, r.raw, r.marks, r.items && signature(r.items)]);

test("list drawings preserve item nodes, separators and nested lists across table layouts", async () => {
  for (const level of ["none", ...optimized]) {
    for (const [expr, input, labels] of [
      ["A+", "aaa", ["A", "A", "A"]],
      ["A*?", "aaa", ["A", "A", "A"]],
      ["A{1,12}", "aaaaa", Array(5).fill("A")],
      ["$sep(A, ',', trailing)", "a,a,a,", ["A", ",", "A", ",", "A", ","]],
      ["$sep(A, A)", "aaaaa", Array(5).fill("A")],
    ]) {
      const grammar = "%start S; S: xs=" + expr + "; A: 'a';";
      const { trace, rows: [[{node}]] } = await run({grammar, input}, level);
      const raw = [...node.children];
      const shown = Bindings.listChildren(trace, node);
      assert.deepEqual(shown.map(x => x.label), labels, expr + " " + level);
      assert.deepEqual(shown.map(x => x.from), labels.map((_, i) => i));
      assert.deepEqual(node.children, raw);
      assert.ok(Bindings.entries(trace, node).every(item => shown.includes(item)));
    }
    const { trace, rows: [[{node}]] } = await run(examples[2], level);
    assert.equal(Bindings.listText(trace, node), '[["a", "bc"], ["d", "ef"], ["g"]]');
    const omitted = await run(examples[12], level);
    assert.equal(Bindings.listText(omitted.trace, omitted.rows[0][0].node), '["!", null, "!"]');
    const nested = Bindings.listChildren(trace, node);
    assert.deepEqual(nested.map(x => [x.from, x.to]), [[0,4],[4,5],[5,9],[9,10],[10,11]]);
    assert.deepEqual(Bindings.listChildren(trace, nested[0]).map(x => x.label), ["Word", ",", "Word"]);
  }
  const {trace, roots: [root]} = await run({grammar: "%start S; S: S 'x' | 'x';", input: "xxx"});
  assert.equal(Bindings.listChildren(trace, root), root.children);
  assert.equal(root.children[0].children[0].label, "S");
});

test("optimized tables preserve the source rows for every accepted path in the examples", async () => {
  for (const example of [...examples, ...require("./guided.json")]) {
    const reference = await run(example, "none");
    for (const level of optimized) {
      const next = await run(example, level);
      assert.equal(next.trace.level, level);
      assert.deepEqual(next.rows.map(signature), reference.rows.map(signature), example.name + " " + level);
    }
  }
});

test("optimized expression shapes cover unit blocks, rotation, trailing syntax and omitted items", async () => {
  const patterns = [
    ["$sep(A, ',')", "a,a,a"], ["$sep(A, ',', +?)", "a,a,a"], ["$sep(A!, ',')", "a,a,a"],
    ["$sep(A, ',', trailing)", "a,a,a,"], ["$sep(A, A)", "aaaaa"], ["$sep(A, (',' ' '))", "a, a"],
    ["$sep(A{1}, ',')", "a,a"], ["$sep($sep(A, ',', +), ';')", "a,a;a"],
    ["A+", "aaa"], ["A*?", "aaa"], ["A*", ""], ["A{1}", "a"], ["(A{1}){1}", "a"],
    ["A{10}", "aaaaaaaaaa"], ["(A{1})+", "aaa"], ["A{1,12}", "aaaaaaaaaa"], ["A{0,16}", "aaaaaaaaaa"],
  ];
  const cases = [
    {grammar: "%start S; S: xs=(A?){3} | E; E: 't' | A? E '&' E; A: '!';", input: "!"},
    {grammar: "%start S; S: xs=A+; A: 'a' | 'a' 'a';", input: "aaa"},
    {grammar: "%start S; S: xs=$sep(A, ','); A: | 'a';", input: ",a,"},
    {grammar: "%start S; U: 'x'; S: xs=$sep(A, ','); A: B; B: 'a';", input: "a,a"},
  ];
  for (const [pattern, input] of patterns) {
    for (const rule of ["A:'a';", "A(_):'a';", "A:B; B:'a'|'b';"]) {
      cases.push({grammar: "%start S; S: xs=" + pattern + "; " + rule, input});
    }
  }
  for (const example of cases) {
    const reference = await run(example, "none");
    assert.ok(reference.rows.length > 0);
    for (const level of optimized) {
      const results = await run(example, level);
      assert.deepEqual(results.rows.map(signature), reference.rows.map(signature), example.grammar + " " + level);
    }
  }
});

test("bypasses and folded shifts have exact children, including prefixes before rejection", async () => {
  for (const level of optimized) {
    const {roots: [s], trace, rows: [[xs]], model} = await run(examples[9], level);
    assert.equal(trace.rules[s.bypass].lhs, "S");
    assert.equal(trace.steps[s.step].rule.lhs, "$sep(A, ',', *)");
    const folds = trace.steps.filter(step => step.fold != null);
    assert.deepEqual(folds.map(step => step.pos), [1, 3]);
    assert.deepEqual(folds.map(step => model.inspect(step.stack.at(-1)).rows[0].items.map(i => i.span)),
      [["0..1"], ["0..1", "2..3"]]);
    assert.equal(xs.items[1].node.inline, true);
    assert.equal(Bindings.origin(trace, xs.items[1].node.children[0]), undefined);
    const bad = await run({...examples[9], input: "a,a,!"}, level);
    assert.equal(bad.trace.steps.at(-1).type, "reject");
    assert.deepEqual(bad.model.inspect(bad.trace.steps.at(-1).stack[0]).rows[0].items.map(i => i.span), ["0..1", "2..3"]);
    const call = await run(examples[0], level);
    const second = call.rows[0][1].items[1].node;
    assert.equal(second.inline, true);
    assert.equal(second.label, "Word");
    assert.deepEqual(call.model.inspect(second).rows[0].items.map(i => i.span), ["10..11", "11..12", "12..13"]);
  }
});

test("terminal coalescing distinguishes aliases and declarations by the original terminal", async () => {
  for (const level of optimized) {
    for (const [grammar, input, name] of [
      ["%start S; S:'a' first=A+|'b' second=A+; A:'c';", "bcc", "second"],
      ["%start S; S:xs=A{1} | ys=B{1}; A:'a'; B:'b';", "b", "ys"],
      ["%start S; S:'a' first=A+|'b' second=A+; A:'c';", "acc", "first"],
      ["%tokentype u8; %start S; S:b'a' first=A+|b'b' second=A+; A:b'c';", "bcc", "second"],
      ["%tokentype T; %token a T::A; %token b T::B; %token c T::C; %start S; S:a first=c+|b second=c+;", "b c c", "second"],
    ]) {
      const {rows: [rows], marks} = await run({grammar, input}, level);
      const row = rows.find(r => r.items);
      assert.equal(row.label, name);
      assert.deepEqual(marks(row, "decl"), [name]);
      assert.ok(row.items?.length);
    }
    const sample = {grammar:"%start S; S: xs=(A|B)+; A:'a'; B:'b';", input:"abba"};
    const {rows: [[xs]]} = await run(sample, level);
    assert.deepEqual(xs.items.map(i => i.node.children[0].label), ["A", "B", "B", "A"]);
  }
});

test("merged alternatives keep later slots across absent and marked optional variants", async () => {
  const grammar = "%start S; S: 'x' A? E left=B+ | 'y' A? E right=B+ | E; E: 't' | A? E '&' E; A:'!'; B:'a';";
  for (const input of ["xtaa", "x!taa", "ytaa", "y!taa"]) {
    const baseline = await run({grammar, input}, "none");
    for (const level of optimized) {
      const visible = await run({grammar, input}, level);
      assert.deepEqual(visible.rows.map(signature), baseline.rows.map(signature), input + " " + level);
    }
  }
});

test("compressed shifts restore their offsets and the Context lookahead", async () => {
  const grammar = "%start S; S: left=A 'b' 'c' 'd' 'x' | right=B 'b' 'c' 'd' 'y'; A: 'a' | 'f'; B: 'a' | 'g';";
  const {trace, rows} = await run({grammar, input:"abcdy"}, "balanced");
  assert.equal(rows[0][0].label, "right");
  assert.deepEqual(trace.steps.filter(s => s.chain).map(s => s.expected), [["'c'"], ["'d'"], ["'x'"], ["'c'"], ["'d'"], ["'y'"], ["eof"]]);
  assert.deepEqual(trace.contexts[4].expected, ["'x'", "'y'"]);
  assert.equal(trace.steps.find(s => s.type === "restore").pos, 1);
});

test("Auto follows %optimize and a table override applies to this run alone", async () => {
  const source = {grammar: "%optimize size; %start S; S: xs='a'+;", input:"aaa"};
  assert.equal((await run(source, "grammar")).trace.level, "size");
  assert.equal((await run(source, "none")).trace.level, undefined);
  assert.equal((await run(examples[0], "grammar")).trace.level, "balanced");
  await assert.rejects(run(source, "unknown"), /expected none/);
  const long = await run({...source,input:"a".repeat(220)}, "speed");
  assert.equal(long.rows[0][0].items.at(-1).span, "219..220");
});

test("all optimized inspector events agree with the independent All paths replay output", async () => {
  for (const sample of [...examples, ...await engine.samples()]) {
    for (const level of optimized) {
      const {trace} = await run(sample, level);
      const {after} = await engine.replay(sample.grammar, sample.input, level, sample.start);
      const expected = after.steps.map(s => [s.kind.toLowerCase(), s.pos, s.state, s.branch, s.checkpoints, s.fold, s.chain,
        s.stack.map(i => after.symbols[i])]);
      const actual = trace.steps.map(s => [s.type, s.pos, s.state, s.branch, s.checkpoints, s.fold ?? null, s.chain ?? null,
        s.stack.map(n => n.stackLabel ?? n.label)]);
      assert.deepEqual(actual, expected, sample.id + " " + level);
    }
  }
});
