// Run from the repository root after building the browser engine.
const assert = require("node:assert/strict");
const { test } = require("node:test");
require("./engine.wasm.js");
const json = require("node:fs").readFileSync(require("node:path").join(__dirname, "../example/json/src/parser.rustylr"), "utf8");
const recoveryCases = require("./recovery-examples.js")(json);
const engine = require("./engine.js");
const { feedTarget, tokenRoute, outcome, nextEvent } = require("./parser.js");
const { prepare, range } = require("./recovery.js");

async function replay(id, text) {
  const { grammar, input } = recoveryCases.find(sample => sample.id === "recovery/" + id);
  return prepare(await engine.recover(grammar, text ?? input), grammar, recoveryCases);
}
const labels = step => step.stack.map(node => node.label);
const phases = trace => trace.steps.map(step => step.phase ?? (step.resume ? "resume" : step.type));

test("Block keeps pre-token states, two separate retries and persistent error locations", async () => {
  const trace = await replay("block");
  assert.equal(outcome(trace).label, "Recovered");
  assert.equal(nextEvent(trace.steps, 0, new Set()), 3);
  assert.equal(nextEvent(trace.steps, 12, new Set()), 13);
  assert.deepEqual(phases(trace), [
    "start", "shift", "shift", "detect", "unwind", "insert", "retry", "absorb",
    "detect", "unwind", "insert", "retry", "absorb", "resume", "reduce", "accept",
  ]);
  const s = trace.steps;
  assert.deepEqual(s.map(step => step.pos), [0, 1, 2, 2, 2, 2, 2, 3, 3, 3, 3, 3, 4, 5, 5, 5]);
  assert.deepEqual(s[3].stack, s[2].stack);
  assert.deepEqual(labels(s[4]), ["{"]);
  assert.equal(s[4].discarded[0], s[2].stack[1]);
  assert.deepEqual(labels(s[5]), ["{", "error"]);
  assert.equal(s[9].discarded[0], s[7].stack[1]);
  assert.deepEqual([5, 7, 10, 12].map(i => range(s[i].repair.node)), ["1..2", "1..3", "1..3", "1..4"]);
  assert.deepEqual(s[13].repair.ghosts, [s[2].stack[1]]);
  const root = s.at(-1).stack[0];
  assert.deepEqual(root.children.map(node => node.label), ["{", "error", "}"]);
  const symbol = root.children[1];
  assert.equal(symbol, s[12].repair.node);
  assert.equal(symbol.children, undefined);
  assert.equal(trace.nodes[symbol.binding.nodeId], symbol);
  assert.equal(symbol.binding.unit, "token");
  assert.equal(symbol.binding.name, "@error");
  assert.equal(trace.chars.slice(symbol.binding.from, symbol.binding.to).join(""), "a??");
  assert.equal(s[5].repair.node.to, 2);
  assert.ok(Object.isFrozen(symbol.binding));
});

test("Feed, token replay and Context count absorption once, skipping internal events", async () => {
  const t = await replay("block");
  assert.deepEqual(t.contexts.map(p => p.steps), [[0], [1], [2], [7], [12], [13]]);
  assert.deepEqual(tokenRoute(t, 0).targets, [1, 2, 7, 12, 13, 15]);
  assert.deepEqual([2, 3, 5, 7, 11, 12, 13].map(i => feedTarget(t.steps, i)), [7, 7, 7, 12, 12, 13, 15]);
  assert.equal(t.steps[7].repair.node.to, 3);
  assert.equal(t.steps[2].repair, undefined);
});

test("Unwinding detaches a reduced subtree and a leaf", async () => {
  const t = await replay("subtree");
  const pop = t.steps.find(s => s.phase === "unwind");
  assert.deepEqual(pop.discarded.map(node => node.label), ["Pair", "c"]);
  assert.deepEqual(pop.discarded[0].children.map(node => node.label), ["a", "b"]);
  assert.equal(range(t.steps.at(-1).repair.node), "1..5");
  assert.deepEqual(labels(pop), ["{"]);
});

test("Insertion reduces on error, then shifts the same lookahead without absorption", async () => {
  const t = await replay("insertion");
  assert.deepEqual(phases(t), ["start", "shift", "detect", "unwind", "reduce", "insert", "retry", "resume", "reduce", "accept"]);
  assert.equal(range(t.steps[5].repair.node), "1..1");
  assert.equal(t.steps[4].rule.lhs, "Gap");
  assert.equal(t.steps[7].pos, 2);
  assert.equal(feedTarget(t.steps, 1), 7);
});

test("A surviving ordinary shift cancels all recovery candidates", async () => {
  const t = await replay("survivor");
  assert.deepEqual(t.branches.map(b => b.accepted), [false, true]);
  const sibling = t.steps[t.steps[t.blocked].survivor];
  assert.equal(sibling.type, "shift");
  assert.equal(sibling.branch, 1);
  assert.equal(sibling.pos, 3);
  assert.equal(t.attempts.length, 0);
  assert.deepEqual(t.results, [1]);
  assert.deepEqual(t.decisions, []);
});

test("Two failed stacks unwind to identical syntax without losing multiplicity", async () => {
  const t = await replay("duplicates");
  assert.deepEqual(t.results, [2, 3]);
  assert.deepEqual(t.decisions, [10]);
  assert.deepEqual(t.steps[10].sources, [5, 9]);
  assert.deepEqual([5, 9].map(i => labels(t.steps[i])), [["A", "b"], ["B", "b"]]);
  assert.deepEqual(t.steps[18].restores, [19]);
  assert.deepEqual(t.steps[19].stack, t.steps[9].stack);
  assert.deepEqual(t.results.map(b => tokenRoute(t, b).targets), [[1, 4, 15, 16, 18], [1, 8, 23, 24, 26]]);
  const ends = t.results.map(b => t.steps[t.branches[b].end]);
  assert.deepEqual(ends.map(s => range(s.repair.node)), ["0..3", "0..3"]);
  assert.deepEqual(ends.map(s => s.repair.ghosts[0].label), ["A", "B"]);
  assert.deepEqual(t.native, ["?", "?"]);
  assert.equal((await replay("duplicates", "ab???y")).native, undefined);
});

test("Saved siblings restore in DFS order, including nested splits on error", async () => {
  const t = await replay("ordered");
  assert.deepEqual(t.attempts.map(a => a.rank), [0, 1, 2]);
  assert.deepEqual(t.steps[t.decisions[0]].restores, [23, 31]);
  const nested = await replay("nested");
  assert.deepEqual(nested.attempts.map(a => a.rank), [0, 0, 1, 1]);
  assert.deepEqual(nested.steps[21].restores, [22, 31]);
  assert.deepEqual(nested.steps[30].restores, [31]);
  assert.equal(nested.results.length, 4);
  const conflict = "%start S; S: A error 'x' | B error 'y'; A: ; B: ;";
  const split = prepare(await engine.recover(conflict, "?x"), conflict);
  assert.deepEqual(split.results, [0]);
  assert.equal(split.attempts.length, 2);
  assert.ok(split.steps.some(s => s.on_error != null));
  for (const i of ["duplicates", "ordered", "nested", "selective", "buffered", "repeated"]) {
    for (const s of (await replay(i)).steps) assert.equal(s.restores.length, s.checkpoints);
  }
});

test("A failed repair or an earlier buffered failure cannot create an extra result", async () => {
  const selective = await replay("selective");
  assert.deepEqual(selective.results, [4, 5]);
  assert.equal(selective.steps[16].phase, "missing");
  const past = await replay("buffered");
  assert.ok(past.steps.some(s => s.phase === "past"));
  assert.deepEqual(past.steps[past.decisions[0]].sources, [6]);
  const again = await replay("repeated");
  assert.deepEqual(again.decisions.map(i => again.steps[i].sources), [[5, 9], [16, 22]]);
  assert.deepEqual(again.results.map(b => range(again.steps[again.branches[b].end].repair.node)), ["0..4", "0..4"]);
});

test("Err is inert in the browser and the recorded result is scoped to the exact example", async () => {
  const t = await replay("semantic");
  assert.ok(t.actionExample && t.branches[0].accepted);
  assert.equal(t.attempts.length, 0);
  assert.ok(!(await replay("semantic", "xx")).actionExample);
});

test("Missing targets and EOF never invent a shift, even after absorption", async () => {
  const missing = await replay("no-target");
  assert.deepEqual(phases(missing), ["start", "detect", "missing", "reject"]);
  assert.equal(missing.steps.at(-1).pos, 0);
  const partial = await replay("incomplete");
  assert.equal(partial.steps.at(-1).type, "reject");
  assert.equal(partial.steps.at(-1).pos, 4);
  assert.equal(partial.attempts.length, 2);
  assert.equal(range(partial.steps.at(-1).repair.node), "1..4");
  assert.deepEqual(phases(await replay("eof")), ["start", "shift", "reject"]);
  const valid = await replay("valid");
  assert.equal(valid.attempts.length, 0);
  assert.equal(valid.steps.at(-1).type, "accept");
});

test("Edited inputs count Unicode scalar values for char and bytes for u8", async () => {
  const unicode = await replay("block", "{a🦀?}");
  assert.equal(range(unicode.steps.at(-1).repair.node), "1..4");
  const bytes = await engine.recover("%% %tokentype u8; %start S; S: b'{' error b'}';", "{🦀}");
  assert.equal(range(bytes.steps.at(-1).stack[0].children[1]), "1..5");
});

test("The ordinary CLI-compatible operation still stops at rejection", async () => {
  const sample = recoveryCases.find(c => c.id === "recovery/block");
  const raw = await engine.parse(sample.grammar, sample.input);
  assert.deepEqual(phases(raw), ["start", "shift", "shift", "reject"]);
  const simple = "%start S; S: 'a' 'b' | 'c';";
  assert.deepEqual(await engine.recover(simple, "ab"), await engine.parse(simple, "ab"));
});

test("A reduction before the synthetic shift ends at the retained prefix", async () => {
  const source = "%start S; S: 'p' Gap error 'x' | 'p' 'a' 'b' 'z'; Gap: ;";
  const t = prepare(await engine.recover(source, "pabx"), source);
  const gap = t.steps.find(s => s.rule?.lhs === "Gap");
  assert.equal(gap.pos, 3);
  assert.equal(range(gap.stack.at(-1)), "1..1");
  assert.equal(range(t.steps.at(-1).repair.node), "1..3");
  assert.ok(t.steps.some(s => s.resume && s.pos === 4));
});

test("Separate blocks keep independent bindings in the final tree", async () => {
  const source = "%start S; S: Block Block; Block: '{' 'a'* '}' | '{' error '}';";
  const t = prepare(await engine.recover(source, "{a?}{??}"), source);
  const blocks = t.steps.at(-1).stack[0].children;
  assert.deepEqual(blocks.map(block => range(block.children[1].binding)), ["1..3", "5..7"]);
  assert.equal(t.attempts.length, 3);
  assert.equal(range(t.steps.at(-1).repair.node), "5..7");
});

test("A later JSON unwind removes a completed error, while sibling errors survive", async () => {
  const t = await replay("json-discard");
  const show = step => step.ranges.map(({node, removed}) => [range(node), removed]);
  assert.deepEqual(show(t.steps[34]), [["6..7", undefined]]);
  assert.deepEqual(show(t.steps[35]), [["6..7", 35]]);
  assert.deepEqual(show(t.steps.at(-1)), [["6..7", 35], ["1..10", undefined]]);
  assert.deepEqual(t.jsonDiagnostics, ["1..10"]);
  const sibling = await replay("json-retain");
  assert.deepEqual(show(sibling.steps.at(-1)), [["2..3", undefined], ["6..7", undefined]]);
  assert.deepEqual(sibling.jsonDiagnostics, ["2..3", "6..7"]);
  const clean = await replay("json-outer");
  assert.deepEqual(show(clean.steps.at(-1)), [["1..10", undefined]]);
  assert.deepEqual(clean.jsonDiagnostics, t.jsonDiagnostics);
  const incomplete = await replay("json-discard", '{"a":{?},');
  assert.equal(incomplete.jsonDiagnostics, undefined);
  assert.equal(incomplete.steps.at(-1).type, "reject");
  assert.deepEqual(show(incomplete.steps.at(-1)), [["6..7", undefined]]);
});

test("Repeated recovery extends one range and restored branches keep their own node identities", async () => {
  const t = await replay("block");
  assert.deepEqual(t.steps.at(-1).ranges.map(row => range(row.node)), ["1..4"]);
  assert.deepEqual(t.steps[9].ranges, []);
  const nested = await replay("json-discard", '{"a":{??},??}');
  assert.equal(nested.jsonDiagnostics, undefined);
  assert.deepEqual(nested.steps.at(-1).ranges.map(r => [range(r.node), r.removed != null]),
    [["6..8", true], ["1..12", false]]);
  const duplicate = await replay("repeated");
  const rows = duplicate.results.map(id => duplicate.steps[duplicate.branches[id].end].ranges);
  assert.deepEqual(rows.map(list => list.map(r => range(r.node))), [["0..4"], ["0..4"]]);
  assert.notEqual(rows[0][0].node, rows[1][0].node);
});

test("Merge actions leave recovery unresolved without inventing a result", async () => {
  const grammar = "%start S; %merge S; S: 'a' | error 'b';";
  const t = prepare(await engine.recover(grammar, "?b"), grammar);
  assert.deepEqual(phases(t), ["start", "deferred", "reject"]);
  assert.ok(t.branches[0].limited);
  assert.equal(outcome(t).label, "Unresolved");
  assert.equal(t.results.length, 0);
  assert.equal(t.attempts.length, 0);
});

test("Recorded example outcomes match the ordered syntax projections", async () => {
  for (const sample of recoveryCases.filter(s => s.native || s.jsonDiagnostics)) {
    const {grammar, input} = sample;
    const t = prepare(await engine.recover(grammar, input), grammar, recoveryCases);
    const ends = t.results.map(id => t.steps[t.branches[id].end]);
    if (t.jsonDiagnostics) {
      assert.equal(ends.length, 1);
      const live = ends[0].ranges.filter(r => r.removed == null);
      assert.deepEqual(live.map(r => range(r.node)), t.jsonDiagnostics);
      continue;
    }
    const values = ends.map(s => {
      const [head, , tail] = s.stack[0].children;
      if (head.binding) return "?";
      if (sample.id === "recovery/ordered") return head.label + "@" + range(tail);
      if (sample.id === "recovery/nested") {
        const [side, error] = tail.children;
        return head.label + side.label + "@" + range(error);
      }
      return head.label;
    });
    assert.deepEqual(values, t.native, sample.id);
  }
});

test("Binding inspection follows the current error node and keeps optimized traces separate", async () => {
  const { Bindings } = require("./bindings.js");
  const { grammar, input } = recoveryCases.find(s => s.id === "recovery/block");
  const t = await engine.recover(grammar, input);
  const root = t.steps.at(-1).stack[0];
  const model = Bindings.model(t, grammar, input);
  const row = model.inspect(root).rows.find(r => r.node?.binding);
  assert.equal(row.node, root.children[1]);
  assert.equal(row.span, "1..4");
  assert.equal(row.raw, "a??");
  // vec! is opaque to the inspector. A direct location expression also
  // links to its action reference.
  assert.deepEqual(row.marks.map(m => grammar.slice(...m.range)), ["error"]);
  const direct = recoveryCases.find(s => s.id === "recovery/subtree");
  const other = await engine.recover(direct.grammar, direct.input);
  const bound = Bindings.model(other, direct.grammar, direct.input)
    .inspect(other.steps.at(-1).stack[0]).rows.find(r => r.node?.binding);
  assert.equal(bound.raw, "abc?");
  assert.deepEqual(bound.marks.map(m => direct.grammar.slice(...m.range)), ["error", "@error"]);
  for (const level of ["balanced", "speed", "size"]) {
    const {recovery_unavailable, ...optimized} = await engine.recover(grammar, input, undefined, level);
    assert.equal(recovery_unavailable, true);
    assert.deepEqual(optimized, await engine.parse(grammar, input, undefined, level));
  }
  const explicit = recoveryCases.find(s => s.id === "recovery/duplicates");
  const auto = await engine.recover(explicit.grammar, explicit.input, undefined, "grammar");
  assert.equal(auto.branches.filter(b => b.accepted).length, 2);
});
