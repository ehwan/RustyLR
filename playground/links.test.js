const test = require("node:test");
const assert = require("node:assert/strict");
const links = require("./links.js");
const {visits, cases} = require("./diagnostics.js");
require("./engine.wasm.js");
const engine = require("./engine.js");

test("file and URL share the same destination, including an empty input", () => {
  const source = "%start S; S: ;";
  for (const target of [
    {op:"grammar"}, {op:"diagram", rule:"S"}, {op:"diagram", rule:"S", start:"S", graph:"fold"},
    {op:"parse",input:"",level:"grammar",step:2,recovery:false}, {op:"analyze", level:"speed"},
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

test("pair targets distinguish cells, ordered reductions and named tokens", async () => {
  const source = `%tokentype Token;
    %token item Token::Item; %token tail Token::Tail;
    %token red Token::Red; %token green Token::Green; %token blue Token::Blue;
    %start Value;
    Value: R tail red | G tail green | B tail blue;
    R: item; G: item; B: item;`;
  const {diagnostics} = await engine.analyze(source, "none");
  const pairs = diagnostics.flatMap(d => d.lookahead ?? []);
  assert.equal(pairs.length, 3);
  assert.equal(pairs[0].selection.state, pairs[2].selection.state);
  assert.deepEqual(pairs[2].result, {kind:"bounded", tokens:2});
  assert.deepEqual(pairs[2].next, [["green"], ["blue"]]);
  const [green,blue] = pairs[2].actions;
  assert.match(green.backtrace.join(" "), /Value -> • G tail green/);
  assert.match(blue.backtrace.join(" "), /Value -> • B tail blue/);
  const selection = pairs[2].selection;
  const target = {op:"lookahead", level:"none", selection};
  const loaded = links.decode(links.encode(target, {source})).target;
  assert.equal(links.findPair(diagnostics, loaded.selection).pair, pairs[2]);
  for (const changes of [{state:999}, {terminal:"bogus"}, {actions:[...selection.actions].reverse()}])
    assert.throws(() => links.findPair(diagnostics, {...selection,...changes}), /could not be matched/);
  assert.throws(() => links.findPair([...diagnostics,...diagnostics], selection), /could not be matched/);
  assert.throws(() => links.validate({...target, selection:{...selection, actions:[]}}));
});

test("distinguish repetition evidence from a search limit", async () => {
  const {diagnostics} = await engine.analyze(require("node:fs").readFileSync(
    require("node:path").join(__dirname,"../example/diagnostics/multiple.rustylr"),"utf8"));
  const pairs = diagnostics.flatMap(d => d.lookahead ?? []);
  const bounded = pairs.find(p => p.result.kind === "bounded");
  assert.equal(bounded.result.tokens, 3);
  assert.deepEqual(bounded.shared, ["'c'"]);
  const proof = pairs.find(p => p.result.kind === "unbounded").result;
  assert.ok(proof.cycle.every(c => c.length > 0));
  assert.ok(proof.repeat[0] < proof.repeat[1]);
  const stop = pairs.find(p => p.result.kind === "unknown").result;
  assert.match(stop.reason, /64-token limit/);
  assert.equal(stop.tokens, undefined);
});

test("only link the observed cell, token class and action pair on a complete trace", async () => {
  const [sample] = require("./guided.json");
  const {diagnostics} = await engine.analyze(sample.grammar, "none", true);
  const t = await engine.parse(sample.grammar, sample.input);
  const hits = diagnostics.flatMap(d => cases(d, t, "none")).filter(o => o.visit);
  assert.equal(hits.length, 1);
  const [{visit, selection}] = hits;
  assert.equal(visit.ambiguous, true);
  assert.equal(t.steps[visit.fork].pos, 3);
  assert.deepEqual(visit.paths.map(p => p.id), [0,1]);
  assert.equal(selection.state, t.cells[visit.fork][0]);
  assert.deepEqual(visits(t, "speed", selection), []);
  assert.deepEqual(visits({...t, attempts:[{}]}, "none", selection), []);
  assert.deepEqual(visits({...t, level:"size"}, "none", selection), []);
  assert.deepEqual(visits(t, "none", {...selection, terminal:"absent"}), []);
  assert.deepEqual(visits(t, "none", {...selection, actions:["r999", "s0"]}), []);
  assert.deepEqual(visits(t, "none", {...selection, state:selection.state+1}), []);
  assert.deepEqual(visits({...t, cells:undefined}, "none", selection), []);
  t.steps[t.branches[1].end].pos--;
  assert.deepEqual(visits(t, "none", selection), []);
});

test("one cell can be visited repeatedly and an example prefix can reject twice", async () => {
  const [sample] = require("./guided.json");
  const {diagnostics} = await engine.analyze(sample.grammar, "none", true);
  const trace = await engine.parse(sample.grammar, "1+2+3+4");
  const options = diagnostics.flatMap(d => cases(d, trace, "none")).filter(o => o.visit);
  assert.ok(options.length > 1);
  assert.equal(new Set(options.map(o => o.visit.fork)).size, options.length);
  for (const {visit} of options) {
    assert.ok(visit.ambiguous);
    for (const {id} of visit.paths) assert.ok(trace.branches[id].path.some(p => p.fork === visit.fork));
  }
  const source = (await engine.samples()).find(s => s.id === "diagnostics/pruned").grammar;
  const report = await engine.analyze(source, "none", true);
  const t = await engine.parse(source, "pbct");
  const [hit] = report.diagnostics.filter(d => d.conflict).flatMap(d => cases(d, t, "none")).filter(o => o.visit);
  assert.equal(hit.visit.ambiguous, false);
  assert.deepEqual(hit.visit.paths.map(p => p.accept), [false,false]);
  t.branches[0].limited = true;
  assert.deepEqual(visits(t, "none", hit.selection), []);
});

test("the same reductions on a terminal class and EOF link only their own cells", async () => {
  const source = "%tokentype char; %start S; S: A | B | A ['0'-'9'] | B ['0'-'9']; A: 'a'; B: 'a';";
  const {diagnostics} = await engine.analyze(source, "none", true);
  const report = diagnostics.find(d => d.conflict);
  assert.equal(report.conflict.tokens.length, 2);
  for (const [input, token] of [["a7", "['0'-'9']"], ["a", "eof"]]) {
    const trace = await engine.recover(source, input);
    const hit = cases(report, trace, "none").filter(c => c.visit);
    assert.equal(hit.length, 1);
    assert.equal(hit[0].token, token);
    const {visit, selection} = hit[0];
    assert.equal(visit.ambiguous, true);
    assert.deepEqual(trace.cells[visit.fork], [selection.state, selection.terminal]);
  }
});

test("session suffix verifies the branch, replay mode, blockers and held column", async () => {
  const revision = "c".repeat(32);
  const start = "Top", input = "λ!y";
  const source = "%start Top; Top: A '!' 'x' | B '!' 'y'; A: 'λ'; B: 'λ';";
  const t = {op:"parse", start, input};
  const open = (suffix, base=t) => links.local({schema:1,targets:[base]}, revision,
    "v1/"+revision+"/1/"+suffix);
  const trace = await engine.parse(source, input, start);
  const at = trace.steps.findIndex(s => s.type === "restore");
  const s = trace.steps[at];
  const suffix = "context/"+(at+1)+"/restore."+s.pos+"."+s.state+"."+s.branch+".2-1";
  const context = open(suffix);
  assert.equal(context.context, true);
  assert.equal(context.recovery, false);
  assert.throws(() => links.validate({...context, recovery:"false"}));
  assert.equal(links.resolve(trace, context), at);
  assert.throws(() => links.resolve(trace, open(suffix.slice(0,-1)+"0")), /no longer matches/);
  const reduce = trace.steps.findIndex(s => s.type === "reduce");
  const r = trace.steps[reduce];
  const key = "step/"+(reduce+1)+"/reduce."+r.pos+"."+r.state+"."+r.branch+".r";
  assert.equal(links.resolve(trace, open(key+trace.rules.indexOf(r.rule)+".2-0")), reduce);
  assert.throws(() => links.resolve(trace, open(key+"999.2-0")), /no longer matches/);
  const replay = await engine.replay(source,input,"size",start,"batch");
  const index = replay.frames.findIndex(([,i]) => replay.after.steps[i].kind === "Prune");
  assert.ok(index > 0);
  const frame = "replay/size/batch/"+(index+1)+"/"+links.frameKey(replay,index);
  assert.equal(links.resolveFrame(replay, open(frame)), index);
  assert.throws(() => open(frame, {...t,op:"replay",level:"size",mode:"first"}), /Invalid/);
  assert.throws(() => open(suffix, {...t,conflict:{}}));
  assert.throws(() => open("replay/size/batch/0/unsafe"));
  const op = replay.after.steps[replay.frames[index][1]];
  op.blocked_at++;
  assert.throws(() => links.resolveFrame(replay, open(frame)), /changed/);
  op.blocked_at--;
  replay.frames[index-1][1] = replay.frames[index][1];
  assert.throws(() => links.resolveFrame(replay, open(frame)), /changed/);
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
