// Optional offline browser coverage. Commands are only inspected as text.
const assert = require("node:assert/strict");
const check = require("./browser-check.cjs");
const links = require("./links.js");

check(async open => {
  const {p, choose, ready, shot} = await open();
  const click = sel => p.click(sel);
  const escape = () => p.keyboard.press("Escape");
  const view = async () => {
    await p.waitForSelector("#copyLink:enabled");
    return links.decode(new URL(await p.inputValue("#viewUrl")).hash.slice(1));
  };
  const command = async () => {
    await click("#commandMode");
    await p.waitForSelector("#copyCommand:enabled");
    return p.inputValue("#viewCommand");
  };
  await choose("diagnostics/multiple");
  await click("#step");
  await p.fill("#stepNumber", "7");
  await p.press("#stepNumber", "Enter");
  await click("#stateButton");
  await click("#statePanel .shareView");
  const context = await view();
  assert.ok(context.target.context);
  assert.equal(context.params.get("sample"),"diagnostics/multiple");
  assert.match(await command(), /'goto 7' 'context' 'quit'/);
  await shot("cli");
  await click("#commandJson");
  assert.match(await p.inputValue("#viewCommand"),/--json -- 'diagnostics\/multiple' '2pbcy'/);
  assert.doesNotMatch(await p.inputValue("#viewCommand"),/goto/);
  await p.evaluate(() => Object.defineProperty(navigator,"clipboard",{value:undefined}));
  await click("#copyCommand");
  assert.ok(await p.locator("#viewCommand").evaluate(el =>
    el === document.activeElement && el.selectionStart === 0 && el.selectionEnd === el.value.length));
  await escape();
  await click("#stateButton");

  await choose("guided/arithmetic");
  await p.fill("#input", "1+2+3+4+5+6");
  await click("#run");
  await ready();
  await click("#comparePaths");
  await p.selectOption("#pairA", "0");
  await p.selectOption("#pairB", "41");
  await click("#pinPair");
  await p.locator("#paths .path").last().click();
  await click("nav .shareView");
  const pinned = await view();
  assert.deepEqual(pinned.target.pair.map(r => r.branch), [1,42]);
  const link = await p.inputValue("#viewUrl");
  await p.goto("about:blank");
  await p.goto(link);
  await p.waitForFunction(() => document.querySelector("#comparePaths").textContent === "Change pair");
  assert.equal(await p.locator("#paths .path").count(),2);
  assert.equal(await p.inputValue("#timeline"), "449");

  // Rewinding to the common prefix keeps Branch 2 for further token clicks.
  await choose("diagnostics/multiple");
  await p.selectOption("#speed","4");
  await p.locator("#tokens button").first().click();
  await p.waitForFunction(() => document.querySelector("#timeline").value === "1");
  await click("nav .shareView");
  const shared = await view();
  assert.equal(shared.target.follow.branch,2);
  assert.equal(shared.target.branch,1);
  const followed = await p.inputValue("#viewUrl");
  await p.goto("about:blank");
  await p.goto(followed);
  await p.waitForFunction(() => document.querySelector("#currentBranch").textContent.includes("Following branch 2"));
  await p.selectOption("#speed","4");
  await p.locator("#tokens button").last().click();
  await p.waitForFunction(() => document.querySelector("#timeline").value === "15");

  // A browser-only or edited example needs a local grammar. Embedding a
  // draft in the link is opt-in and applies to a single invocation only.
  await choose("recovery/block");
  await click("nav .shareView");
  assert.equal((await view()).params.get("sample"), "recovery/block");
  const recovery = await command();
  assert.doesNotMatch(recovery,/--sample|goto/);
  assert.match(await p.innerText("#commandScope"), /without recovery/);
  assert.ok(await p.isVisible("#downloadSource"));
  await escape();
  await p.fill("#grammar",(await p.inputValue("#grammar")) + "\n// draft");
  await click("#run");
  await ready();
  await click("nav .shareView");
  const edited = await view();
  assert.ok(edited.params.has("file") && !edited.params.has("source") && !edited.params.has("sample"));
  await click("#includeSource");
  assert.match((await view()).params.get("source"),/draft$/);
  await escape();
  await click("nav .shareView");
  assert.ok(!(await view()).params.has("source"));
  await escape();

  // Discard a late error from a previous mode. The next request retries.
  await choose("guided/arithmetic");
  await p.evaluate(() => {
    const parse = RustyLR.parse;
    RustyLR.parse = () => new Promise((_,reject) => {
      window.cancelParse = () => { RustyLR.parse = parse; reject(Error("Earlier request failed.")); };
    });
  });
  await click("nav .shareView");
  await click("#commandMode");
  assert.ok(await p.isDisabled("#copyCommand"));
  await click("#linkMode");
  await p.evaluate(() => window.cancelParse());
  assert.match(await command(),/--sample/);
  await p.close();

  for (const width of [320,390]) {
    const mobile = await open(width,760);
    const q = mobile.p;
    await mobile.choose("guided/list-fold");
    await q.selectOption("#treeLevel","balanced");
    await q.waitForFunction(() => document.querySelector("#step").textContent === "Step 18 / 18");
    await q.click("#filesToggle");
    await q.click("#fileActions .shareView");
    await q.click("#commandMode");
    await q.waitForSelector("#copyCommand:enabled");
    assert.match(await q.inputValue("#viewCommand"),/'goto 21'/);
    assert.ok(await q.locator("#share").evaluate(el => el.scrollWidth <= el.clientWidth + 1));
    if (width === 390) await mobile.shot("cli-mobile");
    await q.close();
  }
  console.log("Passed CLI preview, clipboard fallback, file scope, stale requests and branch round trips.");
});
