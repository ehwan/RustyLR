// Run node playground/check-discovery.cjs [screenshot-directory].
const assert = require("node:assert/strict");
const check = require("./browser-check.cjs");

check(async open => {
  const {p, ready, choose, shot} = await open();
  const click = selector => p.click(selector);
  const active = selector => p.evaluate(s => document.activeElement.matches(s), selector);
  const sample = () => p.inputValue("#example");
  const query = term => p.fill("#sampleQuery", term);
  const rows = p.locator("#sampleRows button");
  await click("#help");
  assert.equal(await p.locator("#guide details[open]").count(), 0);
  assert.equal(await p.innerText("#guideDo"), "Show branch 2");
  await click("#guideDo");
  assert.ok(await active("#paths button"));
  const step = await p.innerText("#step");
  await click("#findExamples");
  assert.equal(await rows.count(), await p.locator("#example option").count());
  await rows.first().click();
  assert.equal(await p.innerText("#step"), step);
  await p.fill("#input", "1+2");
  await click("#help");
  await click("#guideSamples");
  assert.ok(await active("#sampleQuery"));
  await query("nothing-matches-this");
  await p.keyboard.press("Enter");
  assert.ok(await p.isVisible("#samples"));
  assert.match(await p.innerText("#sampleCount"), /1 edit hidden/);
  await click("#clearQuery");
  await p.getByRole("button", {name:"Backtracking", exact:true}).click();
  await query("multiple");
  assert.equal(await rows.count(), 1);
  await p.locator("#sampleQuery").evaluate(e =>
    e.dispatchEvent(new KeyboardEvent("keydown", {key:"Enter", isComposing:true, bubbles:true})));
  assert.ok(await p.isVisible("#samples"));
  await p.keyboard.press("ArrowDown");
  assert.ok(await active("#sampleRows button"));
  await p.keyboard.press("ArrowUp");
  assert.ok(await active("#sampleQuery"));
  await p.keyboard.press("Enter");
  await ready();
  assert.equal(await sample(), "diagnostics/multiple");
  await click("#findExamples");
  await p.keyboard.press("Enter");
  assert.ok(await p.isVisible("#samples"));
  await p.keyboard.press("ArrowDown");
  await p.keyboard.press("End");
  await p.focus("#sampleQuery");
  await p.keyboard.press("ArrowDown");
  assert.equal(await p.locator("#sampleRows [tabindex='0']").count(), 1);
  await p.keyboard.press("Escape");
  await click("#help");
  assert.equal(await p.innerText("#guideDo"), "Show the split");
  await click("#guideDo");
  assert.match(await p.innerText("#step"), /^Step 4 /);
  await click("#findExamples");
  await p.getByRole("button", {name:"Edited", exact:true}).click();
  await rows.first().click();
  await ready();
  assert.equal(await sample(), "guided/arithmetic");
  assert.equal(await p.inputValue("#input"), "1+2");
  await click("#help");
  await click("#guideDo");
  assert.ok(await p.isVisible("#events"));
  await p.keyboard.press("Escape");
  await p.fill("#input", "1+");
  await click("#run");
  await ready();
  await click("#help");
  await click("#guideDo");
  await p.waitForSelector("#statePanel");
  await p.keyboard.press("Escape");
  await choose("recovery/block");
  await click("#help");
  await click("#guideDo");
  assert.match(await p.innerText("#step"), /^Step 4 /);
  await choose("bindings/0");
  await click("#help");
  assert.equal(await p.innerText("#guideDo"), "Inspect bindings");
  await click("#guideDo");
  await choose("json");
  await click("#help");
  await click("#guideDo");
  await p.waitForSelector("#railRule");
  await p.keyboard.press("Escape");
  await click("#subset");
  assert.ok(await active("#syntax summary"));
  await p.keyboard.press("Escape");

  for (const value of ["a", "b"]) {
    const source = "%start S; S: '" + value + "';";
    await p.setInputFiles("#grammarFile", {name:"draft.rustylr", mimeType:"text/plain", buffer:Buffer.from(source)});
    await p.waitForFunction(s => document.querySelector("#grammar").value === s &&
      document.querySelector("#status").textContent === "Ready", source);
    await p.fill("#input", value);
  }
  await click("#findExamples");
  await p.getByRole("button", {name:"My files", exact:true}).click();
  assert.equal(await rows.count(), 2);
  await rows.first().focus();
  await p.keyboard.press("End");
  assert.ok(await active("#sampleRows button:last-child"));
  await p.keyboard.press("Home");
  await p.keyboard.press("Enter");
  await ready();
  assert.equal(await p.inputValue("#input"), "a");
  assert.match(await p.inputValue("#grammar"), /'a'/);

  for (const width of [320, 390, 780, 781, 880, 1024]) {
    await p.setViewportSize({width, height:780});
    await p.waitForFunction(() => !!document.querySelector("#fileActions .shareView") === (innerWidth <= 780));
    const overflow = () => p.evaluate(() => document.documentElement.scrollWidth > innerWidth);
    assert.equal(await overflow(), false, "Page overflow at " + width);
    assert.ok(await p.isVisible("#analyze span") && await p.isVisible("#optimize span"));
    if (width <= 780) {
      await click("#filesToggle");
      await p.waitForSelector("#fileActions .shareView");
      assert.equal(await overflow(), false);
      if (width === 390) await shot("mobile-menu");
      await click("#fileActions .shareView");
      await p.waitForSelector("#share");
      await p.keyboard.press("Escape");
      assert.ok(await active("#filesToggle"));
      assert.equal(await p.getAttribute("#filesToggle", "aria-expanded"), "false");
    } else {
      assert.ok(await p.isVisible("nav .shareView"));
    }
    await click("#findExamples");
    if (width === 390) await shot("example-search");
    assert.ok(await p.locator("#samples").evaluate(e => e.scrollWidth <= e.clientWidth));
    await p.keyboard.press("Escape");
    assert.ok(await active("#findExamples"));
  }
});
