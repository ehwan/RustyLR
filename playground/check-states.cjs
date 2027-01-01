// Run node playground/check-states.cjs [screenshot-directory].
const assert = require("node:assert/strict");
const links = require("./links.js");
const check = require("./browser-check.cjs");

check(async open => {
  const {p, choose, shot} = await open();
  const click = selector => p.click(selector);
  const escape = () => p.keyboard.press("Escape");
  const title = text => p.waitForFunction(expected =>
    document.querySelector("#analysisState h3")?.textContent === expected, text);
  const submit = async n => {
    await p.fill("#stateNumber", String(n));
    await p.press("#stateNumber", "Enter");
  };
  await click("#analyze");
  await click(".visited .inspectCell");
  await title("Analysis state 7 · none");
  assert.equal(await p.locator(".lrItems li").count(), 2);
  assert.equal(await p.locator(".lrDot").count(), 2);
  assert.match(await p.locator(".lrDot").first().getAttribute("aria-label"), /3 of 3/);
  assert.match(await p.locator("#lrToken option:checked").innerText(), /'\*'/);
  const actions = await p.locator(".cellEffects li").allTextContents();
  assert.match(actions[0], /Reduce #0/);
  assert.match(actions[1], /Shift/);
  await shot("state");
  await click(".lrFilter");
  assert.equal(await p.locator(".lrItems li").count(), 3);
  await p.selectOption("#lrToken", {index:1});
  assert.equal(await p.locator(".lrItems li").count(), 3);
  const key = await p.inputValue("#lrToken");
  await p.press(".cellEffects .stateLink", "Enter");
  await title("Analysis state 6 · none");
  assert.ok(await p.evaluate(() => document.activeElement.matches("#analysisState h3")));
  await click(".lrBack");
  await title("Analysis state 7 · none");
  assert.equal(await p.inputValue("#lrToken"), key);
  await submit(99999);
  await p.waitForSelector("#stateStatus:text('does not exist')");
  await title("Analysis state 7 · none");
  await click("#analysis .shareView");
  const url = await p.inputValue("#viewUrl");
  const target = links.decode(url.split("#")[1]).target;
  assert.deepEqual(target, {op:"state", index:7, level:"none", analysis:true});
  await escape();
  await click("#stateReturn");
  assert.ok(await p.evaluate(() => document.activeElement.matches(".inspectCell")));
  assert.ok(await p.getAttribute("#stateNumber", "max"));

  // A stale load must never replace the state the user subsequently chose.
  await p.evaluate(() => {
    const view = RustyLR.stateView;
    RustyLR.stateView = (...args) => {
      RustyLR.stateView = view;
      return new Promise(resolve => { window.releaseState = async () => resolve(await view(...args)); });
    };
  });
  await submit(1);
  await submit(0);
  await title("Final state 0 · none");
  await p.evaluate(() => window.releaseState());
  assert.equal(await p.innerText("#analysisState h3"), "Final state 0 · none");
  assert.equal(await p.locator(".lrBack, .lrSource").count(), 0);
  await click(".cellEffects .stateLink");
  await title("Final state 1 · none");
  await click(".lrNeighbors .lrEdge .stateLink");
  await title("Final state 3 · none");
  await click(".lrBack");
  await title("Final state 1 · none");
  await escape();

  await choose("diagnostics/multiple");
  await p.locator("#paths .path").first().click();
  const position = await p.inputValue("#timeline");
  await click("#stateButton");
  await click("#exploreState");
  await p.waitForSelector(".cellEffects p");
  assert.match(await p.innerText(".cellEffects"), /No action/);
  assert.match(await p.innerText("#lrToken option:checked"), /'y'/);
  await p.selectOption("#lrToken", {index:0});
  assert.match(await p.innerText(".cellEffects"), /Shift 'x'/);
  await click("#stateReturn");
  assert.ok(await p.isVisible("#statePanel"));
  assert.equal(await p.inputValue("#timeline"), position);
  await escape();

  await click("#optimize");
  await click("#compareTables");
  await p.waitForSelector("#stateLevel");
  const level = await p.inputValue("#stateLevel");
  await submit(0);
  await title("Final state 0 · " + level);
  await p.selectOption("#stateLevel", "none");
  assert.ok(!await p.isVisible("#analysisState"));
  await submit(0);
  await title("Final state 0 · none");
  assert.equal(await p.locator(".lrBack").count(), 0);
  await escape();

  await click("#analyze");
  await click(".visited .inspectCell");
  await title("Analysis state 8 · none");
  for (const width of [390, 320, 768]) {
    await p.setViewportSize({width, height:844});
    assert.ok(await p.locator("#analysis").evaluate(e => e.scrollWidth <= e.clientWidth));
    assert.ok(await p.isVisible("#analysis .shareView"));
    if (width === 390) await shot("state-mobile");
  }
  await p.locator(".lrSource").last().click();
  await p.waitForSelector("#grammar:focus");
  assert.equal(await p.locator("#grammar").evaluate(e => e.value.slice(e.selectionStart, e.selectionEnd)), "B");
  assert.equal(await p.inputValue("#timeline"), position);
  console.log("Passed LR item selection, state history, stale requests, errors, source links and table origins.");
});
