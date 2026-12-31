const test = require("node:test");
const assert = require("node:assert/strict");
const links = require("./links.js");
require("./engine.wasm.js");
const engine = require("./engine.js");

test("file and URL share the same destination, including an empty input", () => {
  const source = "%start S; S: ;";
  for (const target of [
    {op:"grammar"}, {op:"diagram", rule:"S"}, {op:"diagram", rule:"S", start:"S", graph:"fold"},
    {op:"parse",input:"",level:"grammar",step:2}, {op:"analyze", level:"speed"},
    {op:"state", level:"balanced", analysis:true, index:0}, {op:"optimization", level:"size"},
    {op:"replay", start:"S", input:"字 #+\n", level:"balanced", mode:"batch", frame:4},
    {op:"parse", start:"S", input:"", step:1, context:true},
  ]) {
    const data = links.readReplay(links.header + links.encode(target) + "\r\n" + source);
    assert.deepEqual(data, {source, target});
    assert.deepEqual(links.decode(links.encode(target, {source})).target, target);
  }
  assert.equal(links.readReplay(source), null);
});

test("restore the selected branch by position and choices, never by tree text", async () => {
  const trace = await engine.parse("%start S; S: A | B; A: 'p'; B: 'p';", "p", "S");
  const second = trace.branches[1].end;
  const target = {op:"parse", input:"p", ...links.position(trace,second)};
  assert.equal(target.ordinal, 2);
  assert.throws(() => links.resolve(trace, {...target, ordinal:1}), /no longer matches/);
  assert.equal(links.resolve(trace, links.decode(links.encode(target,{sample:"test"})).target),second);
  assert.throws(() => links.resolve(trace, {...target, path:[]}), /no longer matches/);
  const data = links.readReplay("// rustylr-playground #v=1&input=ab%3Fy&start=S&result=2\nsource");
  assert.equal(data.target.input, "ab?y");
  assert.equal(links.resolve(trace, data.target),second);
  const recovery = {results:[0,1], steps:[{branch:0},{branch:1}],
    branches:[{path:[],end:0,tree:"@error 0..3"},{path:[],end:1,tree:"@error 0..3"}]};
  assert.equal(links.resolve(recovery, data.target),1);
  assert.throws(() => links.resolve(recovery, {result:3}), /unavailable/);
});

test("a new revision cannot redirect an old link into another diagnostic", () => {
  const revision = "a".repeat(32);
  const doc = {schema:1,targets:[{op:"diagram"},{op:"state",index:6,level:"none"}]};
  assert.equal(links.local(doc,revision,"v1/"+revision+"/2").index,6);
  for (const url of ["v1/"+revision+"/3","v1/"+revision+"/0","v1/"+"b".repeat(32)+"/1"])
    assert.throws(() => links.local(doc,revision,url), /Outdated/);
});

test("file references check contents and reject paths and invalid fields", async () => {
  assert.equal(await links.checksum("x\n"),await links.checksum("\uFEFFx\r\n"));
  assert.notEqual(await links.checksum("x"),await links.checksum("z"));
  for (const s of ["v=1&sample=x&result=0","v=2&sample=x","v=1&file=../x.rustylr",
    "v=1&sample=x&source=y","v=1&sample=x&step=2&result=1","v=1&sample=x&step=1&step=2",
    "v=1&sample=x&run=bad","v=1&sample=x&target=null"])
    assert.throws(() => links.decode(s));
  assert.throws(() => links.readReplay(links.header+"v=1&source=x\nabc"));
  assert.throws(() => links.encode({op:"grammar"},{source:"x".repeat(32768)}));
});

test("recovery positions preserve the decision and the second identical result", async () => {
  const cases = require("./recovery-examples.js")("");
  const {grammar, input} = cases.find(c => c.id === "recovery/duplicates");
  const trace = require("./recovery.js").prepare(await engine.recover(grammar, input), grammar, cases);
  for (const [step, event] of [[11, "decision"], [27, "accept"]]) {
    const target = {op:"parse", input, start:trace.start, context:true, ...links.position(trace, step-1)};
    const saved = links.readReplay(links.header + links.encode(target) + "\n" + grammar);
    assert.equal(saved.target.event, event);
    assert.equal(links.resolve(trace, saved.target), step-1);
    if (event === "accept") assert.equal(saved.target.ordinal, 2);
  }
});
