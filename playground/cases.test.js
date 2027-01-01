"use strict";

const test = require("node:test");
const assert = require("node:assert/strict");
const {summarize, difference} = require("./cases.js");
require("./engine.wasm.js");
const engine = require("./engine.js");

async function run(body, input, level = "none", type = "char") {
  const grammar = "%% %tokentype " + type + "; %start S; " + body;
  const t = await engine.parse(grammar, input, "S", level);
  return summarize(t, grammar, input);
}

test("changing associativity can preserve acceptance and multiplicity", async () => {
  const rule = "S: S '+' S | S '*' S | ['0'-'9'];", text = "2+3*4";
  const left = await run("%left '+' '*'; " + rule, text);
  const right = await run("%right '+' '*'; " + rule, text);
  assert.deepEqual([left, right].map(r => r.results.map(g => g.text)), [["((2+3)*4)"], ["(2+(3*4))"]]);
  assert.deepEqual(difference(left, right), ["changed", "Grouping changed"]);
  assert.equal(difference(left, await run(rule, text))[1], "Result count changed");
  assert.equal(difference(left, null)[0], "pending");
  for (const error of ["Unknown start", "Step limit reached"]) {
    assert.equal(difference({error}, left)[0], "unknown");
    assert.equal(difference(left, {error})[0], "unknown");
  }
});

test("equal groupings still have DFS order, multiplicity and written rule names", async () => {
  const a = await run("S:A|B; A:'p'; B:'p';", "p");
  const b = await run("S:B|A; B:'p'; A:'p';", "p");
  assert.deepEqual(a.results.map(r => r.text), ["p", "p"]);
  assert.deepEqual(difference(a,b), ["changed", "Result order changed", true]);
  assert.equal(difference(a, await run("S:A; A:'p';", "p"))[1], "Result count changed");
  assert.equal(difference(a, await run("S:A|C; A:'p'; C:'p';", "p"))[1], "Same grouping · rules differ");
  assert.equal(difference(a, {...a, results:[a.results[0], a.results[0]]})[1], "Same grouping · rules differ");
  const changed = {...a, results:[{key:"other", rules:"B"}, a.results[0]]};
  assert.equal(difference(changed, {...a, results:changed.results.slice().reverse()})[1], "Result order changed");
});

test("flatten generated scaffolding and keep written empty productions at their boundaries", async () => {
  const plain = await run("S:'p';", "p");
  const empty = await run("S: A 'p'; A: ;", "p");
  const literals = await run("S: '(' 'ε' ')';", "(ε)");
  assert.equal(literals.results[0].text, "('(' 'ε' ')')");
  assert.equal(empty.results[0].text, "(εp)");
  assert.equal(difference(plain, empty)[1], "Grouping changed");
  assert.equal(difference(empty, await run("S: 'p' A; A: ;", "p"))[1], "Grouping changed");
  assert.equal(difference(plain, await run("S:'x'? 'p';", "p"))[0], "same");
  const pair = await run("S: 'p' 'p';", "pp");
  for (const level of ["none", "balanced", "speed", "size"]) {
    assert.equal(difference(pair, await run("S: 'p'+;", "pp", level))[0], "same");
    assert.equal(difference(plain, await run("S: A; A: 'p';", "p", level))[1], "Same grouping · rules differ");
  }
});

test("tokenization uses the input mode and labels, independent of table numbering", async () => {
  const text = "🙂\r\n";
  const chars = await run("S: .+;", text);
  const bytes = await run("S: .+;", text, "none", "u8");
  assert.equal(chars.results[0].text, "(🙂␍↵)");
  assert.equal(bytes.tokens.length, 6);
  assert.equal(difference(chars,bytes)[1], "Tokenization changed");
  assert.equal(difference(chars,await run("S: b'a';", text, "none", "u8"))[1], "Tokenization changed · now rejects");
  const tokens = await run("%token id Tok::Id; S: id+;", " id\tid\n", "none", "Tok");
  assert.equal(tokens.results[0].text, "(id id)");
  assert.equal(difference(tokens,{...tokens, tokens:["id","num"]})[1], "Tokenization changed");
  const reject = await run("S:'x';", text);
  assert.deepEqual(difference(reject, reject), ["same", "Both reject"]);
  assert.equal(difference(reject,chars)[1], "Now accepts");
  assert.equal(difference(chars,reject)[1], "Now rejects");
});

test("aborted requests stop before entering the engine", async () => {
  const controller = new AbortController();
  controller.abort();
  await assert.rejects(engine.parse("", "", undefined, "none", controller.signal), {name:"AbortError"});
});
