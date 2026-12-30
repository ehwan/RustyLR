// Run with node --test playground/parser.test.js. No packages are needed.
const test = require("node:test");
const assert = require("node:assert/strict");
const { compareArithmetic, diagram, examples, parse, tracks } = require("./parser.js");

function roots(grammar, input) {
  const { steps, branches } = parse(grammar, input);
  return branches.filter(b => b.accepted).map(({ end }) => {
    assert.equal(steps[end].pos, [...input].length);
    assert.equal(steps[end].stack.length, 1);
    return steps[end].stack[0];
  });
}

test("arithmetic reduces before shifting and exposes both groupings", () => {
  const { grammar, input } = examples[0];
  const trees = roots(grammar, input);
  assert.deepEqual(trees.map(t => t.children[1].label), ["*", "+"]);
  const [sum, , four] = trees[0].children;
  assert.deepEqual([sum.from, sum.to, four.from, four.to], [0, 3, 4, 5]);
  assert.deepEqual(sum.children.map(c => c.label), ["Expr", "+", "Expr"]);
  assert.equal(roots(examples[2].grammar, input).length, 1);
  assert.equal(roots(examples[2].grammar, input)[0].children[1].label, "+");
  assert.equal(roots(grammar, "2+").length, 0);
});

test("arithmetic presets reparse both groupings and preserve the exact original grammar", () => {
  const { grammar } = examples[0];
  for (const input of ["2+3*4", "1*2+3", "7+7+7", "9*9*0"]) {
    const [both, left, right] = compareArithmetic(grammar, input);
    assert.equal(both.grammar, grammar);
    assert.deepEqual(both.trace, parse(grammar, input));
    assert.deepEqual(both.trace.branches.map(b => b.accepted), [true, true]);
    for (const [i, option] of [left, right].entries()) {
      assert.equal(option.declaration, ["%left '+' '*';", "%right '+' '*';"][i]);
      assert.ok(option.grammar.includes(option.declaration));
      assert.equal(compareArithmetic(option.grammar, input)[0].grammar, grammar);
      const { branches, steps } = option.trace;
      assert.deepEqual(branches.map(b => b.accepted), [true]);
      const [a, , b] = steps[branches[0].end].stack[0].children;
      assert.deepEqual([a.to, b.from], i ? [1, 2] : [3, 4]);
      assert.ok(!steps.some(s => s.type === "fork" || s.type === "restore"));
    }
  }
  for (const input of ["2+3", "2+3*4+5", "2+3*4\n", "2/3*4"]) {
    assert.deepEqual(compareArithmetic(grammar, input), []);
  }
  for (const source of [grammar + " // edited", grammar + "\nOther : 'a';", examples[2].grammar]) {
    assert.deepEqual(compareArithmetic(source, "2+3*4"), []);
  }
});

test("later levels bind tighter, equal levels use associativity and missing levels keep the split", () => {
  const expr = "%start E; E : E '+' E | E '*' E | 'x';";
  const grammar = "%right '+'; %left '*'; " + expr;
  for (const input of ["x+x*x", "x*x+x"]) {
    const trees = roots(grammar, input);
    assert.deepEqual(trees.map(t => t.children[1].label), ["+"]);
    assert.deepEqual(roots("%left '*'; %right '+'; " + expr, input).map(t => t.children[1].label), ["*"]);
    assert.equal(roots("%left '+'; " + expr, input).length, 2);
  }
  assert.equal(roots(grammar, "x+x+x")[0].children[0].to, 1);
  assert.equal(roots(grammar, "x*x*x")[0].children[0].to, 3);
  assert.equal(roots("%right '🦀'; %start E; E: E '🦀' E | 'a';", "a🦀a🦀a")[0].children[0].to, 1);
});

test("the rightmost declared terminal supplies precedence even before undeclared punctuation", () => {
  const expr = "%start S; S: A '+' | 'a' 'b' 'c' '+'; A: 'a' 'b' 'c';";
  assert.deepEqual(roots("%left 'a'; %left '+'; %left 'b'; " + expr, "abc+")
    .map(t => t.children[0].label), ["A"]);
  assert.deepEqual(roots("%left 'b'; %left '+'; %left 'a'; " + expr, "abc+")
    .map(t => t.children[0].label), ["a"]);
});

test("a shift survives unless every competing reduction wins, preserving reduce/reduce choices", () => {
  const expr = "%start S; S: A '+' | 'a' B '+' | 'a' '+'; A: 'a'; B: ;";
  const shapes = source => roots(source + expr, "a+").map(t => t.children.map(c => c.label).join(""));
  assert.deepEqual(shapes("%left '+'; %left 'a'; "), ["A+", "aB+", "a+"]);
  assert.deepEqual(shapes("%left 'a'; %left '+'; "), ["aB+", "a+"]);
  const tied = "%left 'a' '+'; %start S; S: A '+' | B '+' | 'a' '+'; A: 'a'; B: 'a';";
  assert.deepEqual(roots(tied, "a+").map(t => t.children[0].label), ["A", "B"]);
});

test("failed paths restore both the earlier stack and the input position", () => {
  const { grammar, input } = examples[1];
  for (const [word, outcomes] of [[input, [false, true]], ["abx", [true, false]], ["ab", [false, false]]]) {
    const { steps, branches } = parse(grammar, word);
    assert.deepEqual(branches.map(b => b.accepted), outcomes);
    const restore = steps[branches[1].start];
    assert.equal(restore.type, "restore");
    assert.equal(restore.pos, 1);
    assert.equal(restore.stack, steps[restore.fork].stack);
    assert.equal(restore.action, steps[restore.fork].actions[1]);
    assert.equal(steps[branches[1].start + 1].stack[0].label, "B");
    if (!outcomes[0]) {
      const reject = steps[branches[0].end];
      assert.equal(reject.pos, 2);
      assert.deepEqual(reject.expected, ["'x'"]);
    }
  }
});

test("EOF conflicts keep all reductions, including distinct paths with identical yields", () => {
  const { grammar, input } = examples[4];
  assert.deepEqual(roots(grammar, input).map(t => t.children[0].label), ["Var", "Type", "Func"]);
  assert.equal(roots("%start S; S : A A; A : | 'a';", "a").length, 2);
  assert.equal(roots("%start S; S : A | B; A : ; B : ;", "").length, 2);
});

test("nullable productions and recursive lists consume exactly the supplied input", () => {
  for (const input of ["", "()", examples[3].input]) {
    const [root] = roots(examples[3].grammar, input);
    assert.deepEqual([root.from, root.to], [0, input.length]);
  }
  assert.deepEqual(roots(examples[3].grammar, "(()"), []);
});

test("LR(1) lookahead distinguishes states with identical LR(0) cores", () => {
  const grammar = "%start S; S: 'a' A 'd' | 'b' A 'e' | 'a' B 'e' | 'b' B 'd'; A: 'c'; B: 'c';";
  for (const word of ["acd", "ace", "bcd", "bce"]) {
    const { branches } = parse(grammar, word);
    assert.deepEqual(branches.map(b => b.accepted), [true]);
  }
});

test("nested checkpoints enumerate every binary bracketing exactly once", () => {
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
    const trees = roots(grammar, "a".repeat(n));
    assert.deepEqual(trees.map(shape).sort(), shapes(n).sort());
  }
});

test("quoted punctuation, escapes, ranges and Unicode scalars are single characters", () => {
  const grammar = "%start S; S : ['a'-'c'] ' ' '|' '\\'' '\\\\' '🦀' '$';";
  assert.equal(roots(grammar, "c |'\\🦀$")[0].to, 7);
  assert.deepEqual(roots(grammar, "d |'\\🦀$"), []);
  assert.equal(roots("%start S; S: 'a' '\\n' 'b';", "a\nb").length, 1);
});

test("invalid grammar, Rust actions and resource limits fail without partial results", () => {
  for (const [source, message] of [
    ["S: 'a';", /%start/],
    ["%start S; S: X;", /Undefined/],
    ["%start S; S: 'a'; S: 'b';", /Duplicate/],
    ["%start S; S: S 'x';", /finite/],
    ["%start S; S: A S | 'x'; A: ;", /cycle/],
    ["%start S; S: 'x' { panic!() };", /Unsupported/],
    ["%start S; S: ['z'-'a'];", /range/],
    ["%start S; S: ['a'-'z'] ['a'-'z'];", /128/],
    ["%start S; S: 'x'", /Line 1/],
    ["%start S; %left; S: ;", /quoted character/],
    ["%start S; %right PLUS; S: ;", /quoted character/],
    ["%start S; %left '+' '+'; S: ;", /Duplicate precedence/],
    ["%start S; %left 'x'; %right 'x'; S: ;", /Duplicate precedence/],
    ["%start S; %left 'x'; S: ['a'-'z'];", /range members/],
    ["%start S; %precedence '+'; S: ;", /%left/],
    ["%start S; S: 'a' %prec '+';", /nonterminal/],
    [" ".repeat(4097), /4096/],
  ]) {
    assert.throws(() => parse(source, ""), message);
    assert.throws(() => diagram(source), message);
  }
  assert.throws(() => parse(examples[0].grammar, "0".repeat(65)), /64/);
  assert.throws(() => parse("%start S; S: S S | 'a';", "aaaaaaa"), /64 branches/);
});

test("diagrams use source alternatives before range expansion or precedence decisions", () => {
  const expected = diagram(examples[0].grammar);
  assert.equal(expected.start, "Expr");
  assert.deepEqual([...expected.definitions], [["Expr", [
    ["Expr", "'+'", "Expr"], ["Expr", "'*'", "Expr"], ["['0'-'9']"],
  ]]]);
  for (const { grammar } of compareArithmetic(examples[0].grammar, "2+3*4"))
    assert.deepEqual(diagram(grammar), expected);

  const name = "Long".repeat(160);
  const { start, definitions } = diagram("%start " + name + "; constructor: '🦀';\n"
    + name + ": | constructor '|' [ 'a' - 'c' ] ['0'-'2'] '\\n' '\\'' '\\\\' | // empty\n;");
  assert.equal(start, name);
  assert.deepEqual([...definitions.keys()], ["constructor", name]);
  assert.deepEqual(definitions.get(name), [[],
    ["constructor", "'|'", "['a'-'c']", "['0'-'2']", "'\\n'", "'\\''", "'\\\\'"], []]);
});

test("a loop preserves the side of the base and leaves nested references intact", () => {
  const once = { paths: [["Term"]] };
  const loop = { paths: [[], ["'+'", "Term"]], repeat: true };
  const { definitions } = diagram(examples[2].grammar);
  assert.deepEqual(tracks("Sum", definitions.get("Sum")), [once, loop]);
  assert.deepEqual(tracks("Sum", [["Term"], ["'+'", "Term", "Sum"]]), [loop, once]);
  assert.deepEqual(tracks("Sum", [["Sum", "'+'", "Term"], []]), [loop]);
  const nested = { paths: [[], ["'('", "Sum", "')'"]], repeat: true };
  assert.deepEqual(tracks("Sum", [["Sum", "'('", "Sum", "')'"], ["Term"]]), [once, nested]);
  const list = diagram(examples[3].grammar).definitions.get("List");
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
