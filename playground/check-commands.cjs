// Optional Bash integration check. Only generate commands from fixed
// fixtures in this test. Never take shell text from a browser or a URL.
const assert = require("node:assert/strict");
const {execFileSync} = require("node:child_process");
const fs = require("node:fs");
const {join,resolve} = require("node:path");
const commands = require("./commands.js");
const links = require("./links.js");
const diff = require("./replay-diff.js");
require("./engine.wasm.js");
const engine = require("./engine.js");
const root = resolve(__dirname,"..");
const cwd = fs.mkdtempSync(join(root,"target","commands-"));
const bin = join(root,"target","debug");
const bash = text => execFileSync("bash", ["--noprofile","--norc","-c",text], {
  cwd, encoding:"utf8", timeout:10000, stdio:["ignore","pipe","pipe"],
  env:{PATH:bin + ":/usr/bin:/bin", HOME:cwd, LANG:"C.UTF-8", RUSTYLR_REPORT_DIR:join(cwd,"cache")},
});

async function check() {
  for (const value of ["","-n","--help","hello 'world'","$HOME ${a} \\ !*","한글 λ 🐙\n",
    "a\t'\n\\$1\n\n","ÿ\u0001\u001b\u007f\u202e", "a$(printf 4)\n!"]) {
    const quoted = commands.quote(value);
    assert.match(quoted,/^[ -~]+$/);
    assert.equal(bash("printf '%s' " + quoted), value);
  }
  const samples = await engine.samples();
  const sample = "diagnostics/multiple", file = "a 'local' file.rustylr";
  const {input,grammar:source} = samples.find(e => e.id === sample);
  fs.writeFileSync(join(cwd,file),source);
  const trace = await engine.parse(source,input);
  const prepare = target => commands.prepare({target,sample,file,source,trace}, engine,links,diff);
  const tree = await prepare({op:"parse",input,context:true,start:trace.start,...links.position(trace,6)});
  assert.match(bash(tree.command),/step 7\/16[\s\S]*All paths after 4 tokens/);
  assert.equal(JSON.parse(bash(tree.json)).steps[6].state,trace.steps[6].state);
  const replay = await prepare({op:"replay",level:"balanced",mode:"batch",frame:4,input,start:trace.start});
  assert.match(bash(replay.command),/Frame 4\/11[\s\S]*Prune/);
  assert.equal(JSON.parse(bash(replay.json)).planning.mode,"batch");
  assert.match(bash((await prepare({op:"diagram",rule:"A"})).command),/A → 'p'/);
  assert.match(bash((await prepare({op:"state",index:0,level:"speed"})).command),/State 0/);
  assert.match(bash((await prepare({op:"optimization",level:"balanced"})).command),/States/);
  const report = await prepare({op:"state",index:8,level:"none",analysis:true});
  assert.equal(report.file,file);
  assert.match(bash(report.command),/Analysis state 8/i);
  const edited = "%start S; S: '-' 'x' | ;";
  fs.writeFileSync(join(cwd,file),edited);
  for (const text of ["-x",""]) {
    const run = await commands.prepare({file,source:edited,target:{op:"parse",input:text,start:"S"}},engine,links,diff);
    assert.equal(JSON.parse(bash(run.command)).chars.join(""),text);
  }
  // Both share modes must replay the exact inputs with the original
  // weights and scope, even when the input starts with a dash.
  const guided = samples.find(e => e.id === "guided/profile");
  const profile = {op:"profile", start:"S", preview:"Spec+", occurrence:1,
    inputs:["ix","ixp","ixa"], weights:[0,40,60]};
  const preview = await commands.prepare({sample:guided.id,source:guided.grammar,target:profile},engine,links,diff);
  assert.match(bash(preview.command),/840 → 860 \(\+20\)/);
  const {preview:edit} = JSON.parse(bash(preview.json));
  assert.deepEqual(edit.weighted,{first:[840,860], all:[920,920]});
  assert.deepEqual(edit.comparisons[0].order,[2,1]);
  const custom = "%start S; S: '-' Spec+ End | 'b' Spec+ End; Spec: 'i' | 'x'; End: 'x' | ;";
  fs.writeFileSync(join(cwd,file),custom);
  const target = {...profile, occurrence:2, inputs:["-ix","bix",""], weights:[1,1,0]};
  const saved = await commands.prepare({file,source:custom,target},engine,links,diff);
  const result = JSON.parse(bash(saved.json));
  assert.deepEqual(result.samples.map(s => s.input), target.inputs);
  assert.deepEqual(result.preview.comparisons.map(r => r.change), ["same","reordered","both_reject"]);
  assert.equal(fs.readFileSync(join(cwd,file),"utf8"),custom);
  assert.ok(!fs.existsSync(join(cwd,"cache")));
  console.log("Passed Bash quoting, actual CLI positions, file inputs, tables and JSON output.");
}
check().catch(error => { console.error(error); process.exitCode = 1; })
  .finally(() => fs.rmSync(cwd,{recursive:true,force:true}));
