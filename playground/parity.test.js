// Build rustylr first. No browser, network or third-party packages required.
const { test } = require("node:test");
const assert = require("node:assert/strict");
const { readFileSync, mkdtempSync, rmSync, writeFileSync } = require("node:fs");
const { tmpdir } = require("node:os");
const { join, resolve } = require("node:path");
const { execFileSync } = require("node:child_process");
const { feedTarget } = require("./parser.js");
const examples = require("./guided.json");
require("./engine.wasm.js");
const { raw, optimization, state } = require("./engine.js");
const root = resolve(__dirname, "..");
const cli = process.env.RUSTYLR_CLI || join(root, "target", "debug", "rustylr");

function native(path, ...args) {
  return JSON.parse(execFileSync(cli, ["playground", path, "--json", ...args], {
    encoding: "utf8", maxBuffer: 16 * 1024 * 1024, timeout: 60000,
  }));
}

async function compare(path, input, start) {
  const source = readFileSync(path, "utf8");
  const trace = await raw({ op: "parse", source, input, start });
  assert.deepEqual(trace, native(path, input, ...(start ? ["--start", start] : [])), path);
  return trace;
}

test("CLI diagnostic links and debugger positions resolve against fresh WASM results", async t => {
  const links = require("./links.js");
  const engine = require("./engine.js");
  const dir = mkdtempSync(join(tmpdir(), "rustylr-links-"));
  t.after(() => rmSync(dir, {recursive:true, force:true}));
  const file = join(dir, "local.rustylr");
  const source = "%% %tokentype char; %start Doc; Doc: L '/' 'l' | R '/' 'r'; L: '日'; R: '日';";
  writeFileSync(file, source);
  const run = (args, input = "") => {
    const output = execFileSync(cli, ["--playground-links","always", ...args], {
      cwd:dir, input, encoding:"utf8", env:{...process.env, RUSTYLR_REPORT_DIR:dir}, timeout:10000,
    });
    const fragments = [...output.matchAll(/#(v1\/[a-f0-9]{32}\/[\w./-]+)/g)].map(m => m[1]);
    const pages = require("node:fs").readdirSync(dir).filter(name => name.endsWith(".html"));
    assert.equal(pages.length, 1);
    const page = readFileSync(join(dir,pages[0]), "utf8");
    const data = JSON.parse(page.match(/type="application\/json">(.*?)<\/script>/s)[1]);
    const revision = page.match(/data-revision="(\w+)"/)[1];
    assert.equal(data.grammar, source);
    return fragments.map(f => links.local(data,revision,f));
  };
  for (const level of ["none","balanced","speed","size"]) {
    const [target] = run(["--analyze","--optimize",level,file]);
    assert.equal(target.op,"lookahead");
    assert.equal(target.level,level);
    const {diagnostics} = await engine.analyze(source,level);
    const {pair} = links.findPair(diagnostics,target.selection);
    assert.equal(pair.result.tokens,2);
  }
  const positions = run(["playground",file,"日/r"],
    "events\ngoto 4\nlink context\nreplay size batch\nevents\nquit\nquit\n");
  const trace = await engine.parse(source,"日/r","Doc");
  const replay = await engine.replay(source,"日/r","size","Doc","batch");
  assert.ok(positions.some(p => p.context && p.step === 4));
  assert.ok(positions.some(p => p.frameKey?.includes("Prune")));
  for (const target of positions.slice(1)) {
    if (target.op === "replay") assert.equal(links.resolveFrame(replay,target),target.frame-1);
    else assert.equal(links.resolve(trace,target),target.step-1);
  }
});

test("CLI and WebAssembly share step, tree, choice and state numbering", async t => {
  const dir = mkdtempSync(join(tmpdir(), "rustylr-parity-"));
  t.after(() => rmSync(dir, { recursive: true, force: true }));
  const path = join(dir, "session.rustylr");
  for (const { grammar, input, start } of [
    ...examples,
    { grammar: "%start A; %start B; A: ; B: '🦀';", input: "🦀", start: "B" },
    { grammar: "%start A; A: 'a'* 'a'*;", input: "aa" },
    { grammar: "%start A; A: 'a'*? 'a'*;", input: "aa" },
    { grammar: "%start S; S: S S | 'a';", input: "aaaa" },
    { grammar: "%start S; S: 'a' | 'b';", input: "z" },
    { grammar: "%start S; S: ;", input: "" },
  ]) {
    writeFileSync(path, grammar);
    const trace = await compare(path, input, start);
    for (const index of new Set(trace.steps.map(s => s.state))) {
      const state = await raw({ op: "state", source: grammar, index });
      assert.equal(state, native(path, "--state", String(index)));
    }
  }
  for (const [path, input] of [
    ["example/calculator/src/parser.rustylr", "num plus num star num"],
    ["example/no_std/src/readings.rustylr", "7;"],
    ["example/diagnostics/multiple.rustylr", "2pbcy"],
    ["example/diagnostics/others.rustylr", "num num <Others>"],
  ]) await compare(join(root, path), input);
});

test("CLI feed prints every action and pauses at the same steps as browser Feed", async t => {
  const dir = mkdtempSync(join(tmpdir(), "rustylr-feed-"));
  t.after(() => rmSync(dir, { recursive: true, force: true }));
  const path = join(dir, "feed.rustylr");
  for (const { grammar, input } of [...examples, { grammar: "%start Empty; Empty: ;", input: "" }]) {
    writeFileSync(path, grammar);
    const { steps } = await raw({ op: "parse", source: grammar, input });
    const groups = [];
    for (let i = 0; i < steps.length - 1;) {
      const end = feedTarget(steps, i);
      groups.push(steps.slice(i + 1, end + 1).map((_, j) => i + j + 2));
      i = end;
    }
    const session = commands => execFileSync(cli, ["playground", path, input], {
      encoding: "utf8", input: commands, timeout: 10000,
    }).split(/^> /m).slice(1, -1).map(group => [...group.matchAll(/^step (\d+)\//gm)].map(m => Number(m[1])));
    assert.deepEqual(session("feed\n".repeat(groups.length + 1)), [...groups, groups[0]]);
    const stop = steps.findIndex(s => s.type === "reduce");
    if (stop > 0) {
      const commands = "goto " + stop + "\nbreak " + steps[stop].state + "\nfeed\n";
      assert.deepEqual(session(commands).at(-1), [stop + 1]);
    }
  }
});

test("every tracked grammar has matching tables, analysis, diagram and initial parse", async t => {
  const files = execFileSync("git", ["ls-files", "-z", "*.rustylr"], {cwd: root, encoding: "utf8"}).split("\0").filter(Boolean);
  assert.ok(files.length);
  for (const file of files) await t.test(file, async () => {
    const path = join(root, file);
    const source = readFileSync(path, "utf8");
    const diagram = await raw({ op: "diagram", source });
    assert.deepEqual(diagram, native(path, "--diagram"));
    assert.deepEqual(await raw({ op: "analyze", source }), native(path, "--analyze"));
    await compare(path, "", diagram.start);
    for (const level of ["balanced", "speed", "size"]) {
      const report = await optimization(source, level);
      assert.deepEqual(report, native(path, "--optimization", level));
    }
  });
});

test("the bundled WASM imports no host functions", async () => {
  const { gunzipSync } = require("node:zlib");
  const bytes = gunzipSync(Buffer.from(globalThis.RustyLRWasm, "base64"));
  const module = await WebAssembly.compile(bytes);
  assert.deepEqual(WebAssembly.Module.imports(module), []);
  assert.deepEqual(WebAssembly.Module.exports(module).filter(e => e.kind === "function")
    .map(e => e.name).sort(), ["execute", "input", "output"]);
});

test("the same grammar diagnostics and limits reach both front ends", async t => {
  const { spawnSync } = require("node:child_process");
  const dir = mkdtempSync(join(tmpdir(), "rustylr-errors-"));
  t.after(() => rmSync(dir, {recursive: true, force: true}));
  const path = join(dir, "broken.rustylr");
  for (const [source, input] of [
    ["%start Missing; A: 'x';", "x"],
    ["%start A; A: 'x'+;", "x".repeat(257)],
    ["%start A; %start B; A: 'a'; B: 'b';", "a"],
    ["%start S; S: S S | 'a';", "aaaaaaa"],
    ["%start S; S: " + "(".repeat(70) + "'a'" + ")".repeat(70) + ";", "a"],
    ["%% %tokentype T; %token a T::A; %start S; S: a;", "A"],
  ]) {
    writeFileSync(path, source);
    const result = spawnSync(cli, ["playground", path, input, "--json"], {encoding: "utf8"});
    assert.equal(result.status, 1);
    assert.equal(result.stdout, "");
    await assert.rejects(raw({op: "parse", source, input}), error => {
      assert.equal(result.stderr.trim(), "Playground: " + error.message.trim());
      return true;
    });
  }
});

test("Optimization and state inspection match the generator's final tables", async t => {
  const dir = mkdtempSync(join(tmpdir(), "rustylr-optimization-"));
  t.after(() => rmSync(dir, { recursive: true, force: true }));
  const path = join(dir, "tables.rustylr");
  for (const { grammar } of examples) {
    writeFileSync(path, grammar);
    for (const level of ["none", "balanced", "speed", "size"]) {
      const baseline = level === "none";
      const report = await optimization(grammar, baseline ? "balanced" : level);
      const side = baseline ? "before" : "after";
      const table = report[side];
      const index = report.decisions.flatMap(d => d[side])[0] ?? 1;
      const row = await state(grammar, index, level);
      assert.equal(row, native(path, "--state", String(index), ...(baseline ? [] : ["--optimization", level])));
      const generator = execFileSync(cli, ["--analyze", "--optimize", level, "--explain-optimization",
        "--state", String(index), path], {encoding: "utf8", timeout: 10000});
      assert.ok(generator.endsWith(row), path);
      assert.ok(generator.includes(table.states + " states, " + table.chains + " shift chains, " +
        table.folded_shifts + " folded shifts"));
      assert.match(generator, new RegExp("Selected layout +" + table.layout + " "));
    }
  }
});

test("bundled samples preserve sources and replay every input identically in native and WASM", async t => {
  const { samples, replay } = require("./engine.js");
  const catalog = await samples();
  const json = (...args) => JSON.parse(execFileSync(cli, ["playground", "--json", ...args], {
    encoding: "utf8", maxBuffer: 16 * 1024 * 1024, timeout: 60000,
  }));
  assert.deepEqual(catalog, json("--samples"));
  assert.deepEqual(catalog.filter(s => !s.path), examples);
  const tracked = execFileSync("git", ["ls-files", "-z", "*.rustylr"], { cwd: root, encoding: "utf8" })
    .split("\0").filter(Boolean);
  assert.deepEqual(catalog.filter(s => s.path).map(s => s.path).sort(), tracked.sort());
  assert.equal(new Set(catalog.map(s => s.id)).size, catalog.length);
  for (const sample of catalog) await t.test(sample.id, async () => {
    const { grammar, input, id, start, path } = sample;
    if (path) assert.equal(grammar, readFileSync(join(root, path), "utf8").replace(/\r\n/g, "\n"));
    const base = await raw({op: "parse", source: grammar, input, start});
    assert.equal(base.branches.some(b => b.accepted), id !== "diagnostics/recovery", id);
    for (const level of ["balanced", "speed", "size"]) {
      const data = await replay(grammar, input, level, start);
      assert.deepEqual(data, json("--sample", id, "--replay", level), level);
      const { frames, before, after } = data;
      assert.equal(before.steps.length, base.steps.length);
      assert.deepEqual(before.steps.map(s => [s.kind.toLowerCase(), s.state, s.pos, s.stack]),
        base.steps.map(s => [s.type, s.state, s.pos, s.stack]));
      assert.equal(after.accepted, before.accepted, level);
      assert.deepEqual(frames[0], [0, 0]);
      assert.deepEqual(frames.at(-1), [before.steps.length - 1, after.steps.length - 1]);
      const stops = [];
      for (let i = 1; i < frames.length; i++) {
        const changed = [];
        for (const [col, track] of [before, after].entries()) {
          const at = frames[i][col], diff = at - frames[i - 1][col];
          assert.ok(diff === 0 || diff === 1);
          if (diff) changed.push(track.steps[at]);
        }
        assert.ok(changed.length > 0);
        if (changed.length === 2) {
          assert.equal(changed[0].pos, changed[1].pos);
          assert.equal(changed[0].kind, changed[1].kind);
        }
        if (changed.some(s => ["Shift", "Restore", "Accept", "Reject"].includes(s.kind))) stops.push(i);
      }
      assert.deepEqual(data.stops, stops);
    }
  });
});

test("native and WASM agree on planning, pruned actions and their blocking tokens", async () => {
  const { samples, replay } = require("./engine.js");
  for (const { id, grammar, input, start } of await samples()) {
    for (const mode of ["batch", "incremental", "first"]) {
      const data = await replay(grammar, input, "balanced", start, mode);
      const native = JSON.parse(execFileSync(cli,
        ["playground", "--sample", id, "--replay", "balanced", "--mode", mode, "--json"],
        { encoding: "utf8", maxBuffer: 16 * 1024 * 1024, timeout: 60000 }));
      assert.deepEqual(data, native, id + " " + mode);
      for (const track of [data.before, data.after]) {
        const cuts = track.steps.filter(s => s.kind === "Prune");
        assert.equal(cuts.length, track.pruned);
        assert.ok(cuts.every(s => s.blocked_at >= s.pos && s.blocked_at <= s.pos + data.planning.window));
      }
    }
  }
});

test("generator v4 snapshots agree without invoking a checker during inspection", {
  skip: !process.env.RUSTYLR_CHECKER && "set RUSTYLR_CHECKER to run the export test",
}, async t => {
  const { certificate } = require("./engine.js");
  const dir = mkdtempSync(join(tmpdir(), "rustylr-inspect-"));
  t.after(() => rmSync(dir, { recursive: true, force: true }));
  const path = join(root, "example/calculator/src/parser.rustylr");
  const source = readFileSync(path, "utf8");
  const file = join(dir, "calculator.json");
  const parser = join(dir, "calculator.rs");
  for (const level of ["none", "balanced", "speed", "size"]) {
    execFileSync(cli, ["--optimize", level, "--emit-certificate", file, path, parser], {
      stdio: ["ignore", "pipe", "pipe"],
    });
    // An existing directory as checker would fail a generation request.
    const flags = level === "none" ? [] : ["--optimization", level];
    const report = JSON.parse(execFileSync(cli,
      ["playground", path, "--json", "--inspect-certificate", file, ...flags],
      { env: { ...process.env, RUSTYLR_CHECKER: dir } }));
    const document = readFileSync(file, "utf8");
    const option = level === "none" ? undefined : level;
    assert.deepEqual(await certificate(source, document, option), report);
    assert.match(report.scope, /Lean not run/);
    assert.match(report.title, /v4$/);
    const stale = JSON.parse(document);
    delete stale.find(([k]) => k === "generator")[1].classifier;
    await assert.rejects(certificate(source, JSON.stringify(stale), option), /grammar snapshot/);
    const old = JSON.parse(document);
    old[0][1] = 3;
    await assert.rejects(certificate(source, JSON.stringify(old), option), /version 4/);
    const bad = JSON.parse(document);
    delete bad.find(([k]) => k === "normalization")[1].choices;
    await assert.rejects(certificate(source, JSON.stringify(bad), option), /normalization/);
  }

  // Optional ambiguity evidence follows the same v4 classifier header.
  const multiple = join(root, "example/diagnostics/multiple.rustylr");
  execFileSync(cli, ["--emit-certificate", file, multiple, parser], { stdio: "pipe" });
  const inspected = native(multiple, "--inspect-certificate", file);
  assert.deepEqual(await certificate(readFileSync(multiple, "utf8"), readFileSync(file, "utf8")), inspected);
  assert.equal(new Map(inspected.details).get("Ambiguity witnesses"), "1");
});

test("DFS profiles preserve mixed outcomes, priorities and explicit weights", async () => {
  const example = examples.find(e => e.id === "guided/profile");
  const inputs = ["ix", "ixp", "ixa"];
  for (const weights of [undefined, [0, 40, 60], [0, 20, 80]]) {
    const report = await raw({ op: "profile", source: example.grammar, inputs, weights });
    const terminal = native(example.id, "--sample", "--profile", "--case", inputs[1],
      "--case", inputs[2], ...(weights ? ["--weights", weights.join(",")] : []));
    assert.deepEqual(report, terminal);
    assert.deepEqual(report.sites[0].visits.map(v => v.outcomes.map(o => o.successes)),
      [[1, 1], [1, 0], [0, 1]]);
    const [shift, reduce] = report.sites[0].visits[0].outcomes;
    assert.deepEqual(shift.lists, [{label: "Spec+", from: 0, to: 2, items: ["i", "x"], spans: [[0, 1], [1, 2]]}]);
    assert.deepEqual(reduce.lists, [{label: "Spec+", from: 0, to: 1, items: ["i"], spans: [[0, 1]]}]);
    assert.equal(reduce.group.label, "End");
  }
});

test("grammar-only witnesses match the CLI and carry no workload", async () => {
  const { grammar, id } = examples.find(e => e.id === "guided/profile");
  const report = await raw({ op: "profile", source: grammar });
  assert.deepEqual(report, native(id, "--sample", "--profile", "--find-examples"));
  const site = report.sites[0];
  assert.equal(site.weighted_first, null);
  for (const key of ["shift_only", "reduce_only", "both"]) {
    const v = site.visits[site.examples[key]];
    assert.equal(v.reading, key);
    const input = report.samples[v.sample].input;
    const check = await raw({ op: "profile", source: grammar, inputs: [input] });
    assert.equal(check.sites[0].visits.find(x => x.fork === v.fork).reading, key);
  }
});

test("grammar edit previews preserve the original sample order in the CLI and WebAssembly", async () => {
  const { grammar:source, id } = examples.find(e => e.id === "guided/profile");
  const inputs = ["ix","ixp","ixa","ix!","i"];
  const weights = [0,20,80,0,0];
  const report = await raw({op:"profile", source, inputs, weights, preview:"Spec+", occurrence:1});
  const args = inputs.slice(1).flatMap(s => ["--case",s]);
  assert.deepEqual(report, native(id, "--sample", "--profile", "--preview=Spec+", "--occurrence", "1",
    ...args, "--weights", weights.join(",")));
  const {weighted, comparisons} = report.preview;
  assert.deepEqual(weighted, {first:[820,780], all:[860,860]});
  assert.deepEqual(comparisons.map(r => r.change), ["reordered", "same", "same", "both_reject", "same"]);
  assert.deepEqual(comparisons[0].order, [2,1]);
  assert.equal(comparisons[3].after.failure.position, 2);
  assert.match(comparisons[0].after.results[0], /Spec\+\? \["i"\] End "x"/);
  await assert.rejects(raw({op:"profile",source,inputs,preview:"Spec+",occurrence:2}),/occurrence/);
});
