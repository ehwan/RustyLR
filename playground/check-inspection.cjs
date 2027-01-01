// Run node playground/check-inspection.cjs [screenshot-directory].
const assert = require("node:assert/strict");
const check = require("./browser-check.cjs");

check(async open => {
  const {p, choose, ready, shot} = await open();
  const visible = selector => p.locator(selector).isVisible();
  const click = selector => p.locator(selector).click();
  const expectTool = async selector => assert.deepEqual(
    await p.locator("#statePanel:visible, #bindingPanel:visible, #recoveryPanel:visible").evaluateAll(els => els.map(e => e.id)),
    selector ? [selector] : []);
  assert.equal(await visible("#groupings"), false);
  await click("#precedence summary");
  assert.equal(await visible("#groupings"), true);
  await p.evaluate(() => {
    const original = RustyLR.state;
    RustyLR.state = () => {
      RustyLR.state = original;
      throw Error("Temporary failure");
    };
  });
  await click("#stateButton");
  await expectTool("statePanel");
  assert.equal(await visible("#groupings"), false);
  assert.equal(await visible("#grammar"), false);
  assert.equal(await visible("#statePanel:modal"), false);
  await p.waitForSelector("#stateDetails:text('Temporary failure')");
  await click("#contextItems summary");
  await click("#contextItems summary");
  await p.waitForSelector("#stateDetails:text('Production Rules')");
  await click("#next");
  assert.match(await p.innerText("#stateStep"), /Step 14/);
  await click("#contextSize");
  assert.equal(await visible("#statePanel:modal"), true);
  await click("#contextSize");
  await click("#first");
  await click("#play");
  await p.setViewportSize({width:390, height:844});
  await p.waitForSelector(".viewer > #statePanel[open]");
  assert.equal(await p.getAttribute("#play", "aria-label"), "Pause");
  assert.equal(await p.evaluate(() => document.activeElement.id), "play");
  await click("#play");
  await p.setViewportSize({width:1366, height:768});
  await p.waitForSelector("main > #statePanel[open]");
  await p.keyboard.press("Escape");
  assert.equal(await visible("#grammar"), true);

  await choose("json");
  const location = () => p.locator("#grammar").evaluate(g => [g.selectionStart, g.selectionEnd, g.scrollTop]);
  await p.locator("#grammar").evaluate(g => { g.setSelectionRange(4, 14); g.scrollTop = 130; });
  const before = await location();
  await click("#stateButton");
  await click("#contextSize");
  await click("#contextSize");
  await p.keyboard.press("Escape");
  assert.deepEqual(await location(), before);
  await choose("diagnostics/multiple");
  await p.locator("#paths .path").first().click();
  await click("#stateButton");
  await p.waitForSelector("#stateDetails:text('Production Rules')");
  await shot("context");
  await p.locator("#paths .path").last().click();
  assert.match(await p.innerText("#stateStep"), /Branch 2 · Step 12/);
  assert.equal(await p.innerText("#expected"), "'y'");
  await click("#bindingToggle");
  await expectTool("bindingPanel");
  await click("#bindingToggle");
  await expectTool();

  await choose("recovery/block");
  await expectTool("recoveryPanel");
  assert.equal(await visible("#branchPanel"), false);
  await p.locator("#positions button").first().click();
  assert.match(await p.innerText("#message"), /NoAction/);
  await click("#bindingToggle");
  await expectTool("bindingPanel");
  await click("#stateButton");
  await expectTool("statePanel");
  await click("#recoveryToggle");
  await expectTool("recoveryPanel");
  await p.selectOption("#treeLevel", "balanced");
  await ready();
  assert.match(await p.innerText("#parsePolicy"), /Recovery off/);
  await click("#parsePolicy button");
  await ready();
  assert.equal(await p.innerText("#status"), "Recovered");
  assert.equal(await visible("#parsePolicy"), false);

  await choose("recovery/duplicates");
  assert.equal(await p.locator("#recoveryPanel .path").count(), 2);
  await shot("recovery");
  await p.locator("#recoveryPanel .path").last().click();
  assert.match(await p.innerText("#message"), /Result 2 of 2/);
  for (const width of [320, 390, 780, 781, 820, 940, 1024, 1366]) {
    await p.setViewportSize({width, height:width > 780 ? 768 : 844});
    for (const name of ["guided/arithmetic", "recovery/duplicates"]) {
      await choose(name);
      for (const tool of ["stateButton", "bindingToggle"]) {
        await click("#" + tool);
        const bounds = await p.evaluate(() => {
          const box = s => document.querySelector(s).getBoundingClientRect();
          return {width:document.documentElement.scrollWidth, tree:box("#viewport").height,
            controls:box(".controls").bottom + scrollY, binding:box("#bindingPanel").height};
        });
        assert.ok(bounds.width <= width + 1 && bounds.tree >= 105 &&
          (width <= 780 || bounds.controls <= 769) && (tool !== "bindingToggle" || bounds.binding >= 110),
          JSON.stringify({name, width, tool, bounds}));
      }
    }
  }
  const short = await open(1024, 600);
  const q = short.p;
  const layout = () => q.evaluate(() => {
    const box = selector => document.querySelector(selector).getBoundingClientRect();
    return {playback:box(".controls").bottom + scrollY, viewer:box(".viewer").bottom + scrollY,
      guide:box(".about").bottom + scrollY, tree:box("#viewport").height};
  });
  for (const width of [781, 980, 1024, 1050, 1051, 1080, 1280]) {
    await q.setViewportSize({width, height:600});
    const bounds = await layout();
    assert.ok(bounds.playback <= 600 && bounds.guide <= 600 && bounds.tree >= 100, JSON.stringify({width,bounds}));
    await q.click("#precedence summary");
    const expanded = await layout();
    assert.ok(expanded.playback <= expanded.viewer, JSON.stringify({width,expanded}));
    await q.click("#bindingToggle");
    assert.equal(await q.locator("#precedence").getAttribute("open"), null);
    assert.ok(await q.locator("#bindingPanel").evaluate(el => el.clientHeight >= 108));
    await q.focus("#first");
    await q.keyboard.press("Tab");
    assert.ok(await q.locator("#prev").evaluate(el => el === document.activeElement &&
      el.getBoundingClientRect().bottom <= innerHeight));
    await q.click("#bindingToggle");
  }
  await q.fill("#input", "1+2+3+4+5+6");
  await q.click("#run");
  await short.ready();
  assert.equal(await q.locator("#paths .path").count(), 42);
  for (const [width, height] of [[1280, 600], [781, 674], [1024, 675], [1050, 720], [1051, 675], [1080, 674]]) {
    await q.setViewportSize({width, height});
    const bounds = await layout();
    assert.ok(bounds.playback <= Math.min(height, bounds.viewer) && bounds.tree >= 100,
      JSON.stringify({width,height,bounds}));
  }
  await q.close();
  const mobile = await open(390, 844);
  await mobile.choose("recovery/duplicates");
  await mobile.shot("mobile-recovery");
  await mobile.p.locator("#bindingToggle").tap();
  assert.ok(await mobile.p.evaluate(() => document.querySelector(".controls").getBoundingClientRect().bottom +
    scrollY <= innerHeight));
  console.log("Passed live Context, retry, focus, tool switching, recovery and responsive layout checks.");
});
