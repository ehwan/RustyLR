// Optional offline browser checks. Build the engine, viewer and debug CLI first.
const assert = require("node:assert/strict");
const {execFileSync} = require("node:child_process");
const fs = require("node:fs");
const path = require("node:path");
const {pathToFileURL} = require("node:url");
const {chromium} = require("playwright");
const links = require("./links.js");
const url = pathToFileURL(path.join(__dirname, "index.html")).href;
const root = path.join(__dirname, "..");
const cli = path.join(root, "target/debug/rustylr");
const dir = fs.mkdtempSync(path.join(root, "target/links-"));

function reports(...args) {
  return session("", ...args);
}

function session(input, ...args) {
  const output = execFileSync(cli, ["--playground-links", "always", ...args], {
    cwd: root, input, encoding:"utf8", env:{...process.env, RUSTYLR_REPORT_DIR:dir}
  });
  return output.match(/file:\/\/\/\S+/g) ?? [];
}

async function check(browser) {
  const errors = [];
  const p = await browser.newPage({offline:true, viewport:{width:1440, height:960}});
  p.on("pageerror", e => errors.push(e.message));
  p.on("request", req => { if (/^https?:/.test(req.url())) errors.push(req.url()); });
  p.on("console", m => { if (m.type() === "error") errors.push(m.text()); });
  p.setDefaultTimeout(5000);
  try {
    const profile = ["playground", "--sample", "guided/profile", "--profile"];
    await p.goto(reports(...profile)[0]);
    await p.waitForSelector("#profileExamples button");
    assert.deepEqual(await p.locator("#profileExamples code").allTextContents(), ['"ixp"', '"ixa"', '"ix"']);
    assert.match(await p.textContent("#profileSearch"), /Generated/);
    await p.goto(reports(...profile, "--case", "ixp", "--case", "ixa", "--weights", "0,40,60")[0]);
    await p.waitForSelector("#profileWork .weighted");
    assert.deepEqual(await p.locator("#profileWork .weighted > *").allTextContents(), ["Weighted","840","860","920"]);
    assert.match(await p.textContent("#profileSearch"), /Observed/);
    await p.goto(reports(...profile, "--preview=Spec+", "--occurrence", "1")[0]);
    await p.waitForSelector("#editWork button");
    assert.equal(await p.textContent("#editChange"), "First result changed");
    assert.match(await p.textContent("#editFrom"), /Spec\+/);
    assert.equal(await p.locator(".reading[aria-pressed=true]").count(), 0);
    const grammar = "example/diagnostics/multiple.rustylr";
    const [first] = reports(grammar, path.join(dir, "out.rs"));
    await p.goto(first);
    await p.waitForSelector("#evidence button");
    assert.equal(await p.inputValue("#input"), "1n+n+n");
    assert.equal(await p.inputValue("#timeline"), "7");
    assert.equal(await p.textContent("#status"), "Syntax accepted");
    for (const n of [2, 3, 1]) {
      const choice = p.locator("#evidence button").nth(n-1);
      await choice.click();
      assert.equal(await choice.getAttribute("aria-pressed"), "true");
      assert.equal(await p.textContent("#status"), "Syntax accepted");
    }
    const grouped = reports("--analyze", "example/diagnostics/grouped.rustylr");
    await p.goto(grouped[2]);
    await p.waitForSelector(".pairVerdict");
    assert.match(await p.innerText(".pairChoices [aria-pressed=true]"), /Reduce B . Reduce C/);
    await p.click(".pairChoices button:first-child");
    assert.match(await p.innerText(".pairVerdict"), /k ≤ 3/);
    await p.click(".pairTraces summary");
    assert.match(await p.innerText(".pairTraces"), /S -> • A /);
    // A pair button always opens its own state, even after an unsent edit.
    await p.fill("#stateNumber", "0");
    await p.click(".pairState");
    await p.waitForFunction(() => document.querySelector("#analysisState").textContent.includes("Analysis state 2"));
    assert.equal(await p.inputValue("#stateNumber"), "2");
    await p.fill("#stateNumber", "1");
    await p.click("#analysis .shareView");
    const shared = links.decode((await p.inputValue("#viewUrl")).split("#")[1]).target;
    assert.deepEqual(shared, {op:"state", index:2, level:"none", analysis:true});
    await p.keyboard.press("Escape");

    await p.click(".pairBack");
    assert.equal(await p.isVisible("#lookahead"),false);
    assert.ok(await p.getAttribute("#stateNumber","max"));
    assert.equal(await p.evaluate(() => document.activeElement.textContent), "Compare lookahead");

    const source = path.join(dir,"custom.rustylr");
    fs.writeFileSync(source, "%% %tokentype char; %start Root; %start Other; Root: 'a'; Other: 'x'; Lost: Leaf; Leaf: 'z';");
    const [lost] = reports(source, path.join(dir,"custom.rs"));
    await p.goto(lost);
    await p.waitForSelector('#graphModes [data-view=near][aria-pressed=true]');
    assert.equal(await p.inputValue("#railRule"), "Lost");
    assert.match(await p.innerText("#graphPanel"), /Unreachable from Root/);

    const positions = session("goto 7\nlink context\nreplay balanced batch\nevents\nquit\nquit\n",
      "playground", grammar, "2pbcy");
    await p.goto(positions.find(s => s.includes("/context/7/")));
    await p.waitForSelector("#statePanel[open]");
    assert.equal(await p.inputValue("#timeline"), "6");
    await p.goto(positions.find(s => s.includes("/batch/4/")));
    await p.waitForFunction(() => document.querySelector("#replayTime").value === "3");
    await p.click("#modeEvents summary");
    await p.click('[data-frame="incremental-8"]');
    assert.equal(await p.inputValue("#replayMode"), "incremental");
    assert.match(await p.innerText("#replayTracks"), /Restore/);

    // Browser recovery would accept this input. The linked CLI step rejected it.
    fs.writeFileSync(source, "%% %tokentype char; %start S; S: 'a' 'b' | 'a' error 'b';");
    const reject = session("events\nquit\n","playground",source,"a?b").find(s => s.includes("/reject."));
    await p.goto(reject);
    await p.waitForFunction(n => document.querySelector("#timeline").value === String(n-1),
      Number(reject.split("/step/")[1].split("/")[0]));
    await p.click("header .shareView");
    await p.waitForFunction(() => document.querySelector("#viewUrl").value.includes("recovery"));
    assert.equal(links.decode((await p.inputValue("#viewUrl")).split("#")[1]).target.recovery, false);
    await p.keyboard.press("Escape");

    // Switching tables must not introduce recovery events, nor seed the
    // unoptimized inspector with a state from the optimized trace.
    await p.selectOption("#treeLevel", "balanced");
    await p.waitForFunction(() => !document.querySelector("#timeline").disabled);
    await p.click("#analyze");
    await p.waitForSelector("#stateNumber");
    assert.equal(await p.inputValue("#stateNumber"), "0");
    await p.keyboard.press("Escape");
    await p.selectOption("#treeLevel", "none");
    await p.waitForFunction(() => !document.querySelector("#timeline").disabled);
    assert.equal(await p.textContent("#status"), "Syntax rejected");
    await p.click("#run");
    await p.waitForFunction(() => !document.querySelector("#timeline").disabled);
    assert.equal(await p.textContent("#status"), "Syntax rejected");

    // Inspecting the unoptimized column must land on the same rejection.
    await p.goto(reports("playground", source, "a?b", "--replay", "balanced")[0]);
    await p.waitForSelector(".inspectReplay");
    await p.locator("#replayTime").press("End");
    await p.locator(".inspectReplay").first().click();
    await p.waitForFunction(() => !document.querySelector("#timeline").disabled);
    assert.equal(await p.textContent("#status"), "Syntax rejected");
    assert.equal(await p.textContent("#message strong"), "Reject");

    const cases = reports("example/diagnostics/three.rustylr", path.join(dir, "out.rs"));
    assert.equal(cases.length, 3);
    for (const [i, pair] of [[0, [1,2]], [1, [1,3]], [2, [2,3]]]) {
      await p.goto(cases[i]);
      await p.waitForFunction(pair => pair.every((b,j) =>
        document.querySelectorAll("#evidence button")[j+1]?.textContent.startsWith("Branch " + b)), pair);
    }
    const state = reports("--analyze", "--analysis-state", "6", grammar).at(-1);
    await p.goto(state);
    await p.waitForFunction(() => document.querySelector("#analysisState").textContent.includes("Analysis state 6"));
    await p.goto(first);
    await p.getByText(/Outdated link/).first().waitFor();
    assert.equal(await p.isVisible("#evidence"), false);
    await p.goto(reports("playground", grammar, "--diagram", "--rule", "Expr")[0]);
    await p.waitForSelector("#railView svg");
    assert.equal(await p.inputValue("#railRule"), "Expr");
    await p.click("#showGraph");
    await p.click("#graphModes [data-view=near]");
    await p.click("#railroad .shareView");
    const graph = await p.inputValue("#viewUrl");
    assert.equal(links.decode(graph.split("#")[1]).target.graph, "near");
    await p.goto(graph);
    await p.waitForSelector('#graphModes [data-view=near][aria-pressed=true]');
    await p.goto(url);
    await p.waitForSelector("#bindingToggle");
    for (const [step, position] of [[11, {step:11}], [27, {result:2}]]) {
      const target = {op:"parse", input:"ab?y", start:"S", ...position, context:true};
      await p.goto(url + "#" + links.encode(target, {sample:"recovery/duplicates"}));
      await p.waitForFunction(n => document.querySelector("#statePanel").open &&
        +document.querySelector("#timeline").value === n-1, step);
      await p.click("#statePanel .shareView");
      const download = p.waitForEvent("download");
      await p.click("#saveReplay");
      const file = path.join(dir, "position.rustylr");
      await (await download).saveAs(file);
      await p.goto(url);
      await p.waitForSelector("#bindingToggle");
      await p.setInputFiles("#grammarFile", file);
      await p.waitForFunction(n => document.querySelector("#statePanel").open &&
        +document.querySelector("#timeline").value === n-1, step);
      await p.keyboard.press("Escape");
    }
    assert.deepEqual(errors, []);
  } catch (error) {
    console.error(errors, await p.locator("body").innerText().then(t => t.slice(0, 350)));
    throw error;
  }
}

(async () => {
  const browser = await chromium.launch();
  try { await check(browser); }
  finally {
    await browser.close();
    fs.rmSync(dir, {recursive:true});
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
