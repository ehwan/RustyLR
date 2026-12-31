// Optional browser coverage. Run node playground/check-trace.cjs.
const assert = require("node:assert/strict");
const { join } = require("node:path");
const { pathToFileURL } = require("node:url");
const { chromium } = require("playwright");

async function check(browser) {
  const errors = [];
  const p = await browser.newPage({offline:true, reducedMotion:"reduce", locale:"en-US",
    viewport:{width:1366, height:768}});
  p.on("pageerror", error => errors.push(error.message));
  p.on("request", req => { if (/^https?:/.test(req.url())) errors.push(req.url()); });
  p.setDefaultTimeout(5000);
  await p.goto(pathToFileURL(join(__dirname, "index.html")).href);
  const ready = () => p.waitForSelector("#bindingToggle");
  const click = name => p.locator("#" + name).click();
  const step = async expected => assert.equal(await p.textContent("#step"), "Step " + expected);
  const run = async text => {
    await p.fill("#input", text);
    await click("run");
    await ready();
  };
  await ready();
  const rows = p.locator("#eventRows button"), paths = p.locator("#paths .path");
  await step("13 / 20");
  await click("feed");
  await step("14 / 20");
  await click("prev");
  await click("play");
  await click("step");
  await step("14 / 20");
  assert.equal(await p.inputValue("#stepNumber"), "14");
  await p.fill("#stepNumber", "21");
  await p.press("#stepNumber", "Enter");
  assert.ok(await p.isVisible("#events"));
  await p.fill("#stepNumber", "19");
  await p.press("#stepNumber", "Enter");
  await click("next");
  await step("20 / 20");
  assert.ok(await p.isDisabled("#next"));
  assert.ok(await p.locator("#next:focus").count());
  await p.keyboard.press("Enter");
  await step("20 / 20");
  assert.ok(await p.isDisabled("#feed"));
  assert.equal(await p.getAttribute("#play", "aria-label"), "Replay from start");
  await click("step");
  await p.selectOption("#eventFilter", "all");
  await rows.last().focus();
  await p.keyboard.press("Home");
  await p.keyboard.press("ArrowDown");
  const state = (await rows.nth(1).innerText()).match(/State (\d+)/)[1];
  assert.equal(await rows.nth(1).evaluate(el => el === document.activeElement), true);
  await p.fill("#findState", state);
  await click("stateStops button");
  await p.selectOption("#eventFilter", "break");
  assert.ok(await rows.count());
  await click("replayStart");
  await step("2 / 20");
  assert.match(await p.textContent("#message"), /Breakpoint/);

  await run("1+2+3+4+5+6");
  await click("step");
  assert.match(await p.textContent("#stateStops"), new RegExp("State " + state));
  await click("stateStops button");
  await click("traceEnd");
  await step("450 / 450");
  assert.equal(await paths.count(), 42);
  await p.locator("#jump button").first().click();
  await step("7 / 450");
  await click("comparePaths");
  await p.selectOption("#pairA", "0");
  await p.selectOption("#pairB", "0");
  assert.ok(await p.isDisabled("#pinPair"));
  await p.selectOption("#pairB", "41");
  assert.match(await p.innerText("#sharedChoice"), /Step 7 .* Token 3/);
  await click("pinPair");
  assert.equal(await paths.count(), 2);
  await paths.last().click();
  await step("450 / 450");
  for (const width of [320, 375, 390, 540, 650, 660, 780, 781, 820, 940, 1040, 1100, 1366]) {
    await p.setViewportSize({width, height:768});
    const dimensions = await p.evaluate(() => {
      const box = id => document.getElementById(id).getBoundingClientRect();
      return {width:document.documentElement.scrollWidth, slider:box("timeline").width,
        gap:box("step").left - box("timeline").right, right:box("step").right};
    });
    assert.ok(dimensions.width <= width + 1 && dimensions.right <= width && dimensions.slider > 70 &&
      dimensions.gap >= 4, JSON.stringify({width, dimensions}));
  }
  await click("step");
  await p.selectOption("#eventFilter", "accept");
  assert.equal(await rows.count(), 42);
  await rows.nth(1).click();
  assert.match(await p.textContent("#currentBranch"), /Branch 2 .* Outside pair/);
  await click("comparePaths");
  await click("allBranches");
  assert.equal(await paths.count(), 42);
  assert.equal(await paths.nth(1).getAttribute("aria-pressed"), "true");

  await p.fill("#grammar", "%start S; S: A 'b' 'x' | B 'b' 'y' | C 'b' 'z'; A:'a'; B:'a'; C:'a';");
  await run("abz");
  await click("comparePaths");
  await p.selectOption("#pairA", "1");
  await p.selectOption("#pairB", "2");
  await click("pinPair");
  await step("10 / 16");
  await paths.last().click();
  await step("13 / 16");
  await click("step");
  await click("branchEnd");
  await step("16 / 16");
  await click("stateButton");
  await click("breakpoint");
  await p.keyboard.press("Escape");
  await p.selectOption("#treeLevel", "balanced");
  await ready();
  await click("step");
  assert.equal(await p.textContent("#stateStops"), "");
  await p.keyboard.press("Escape");
  await p.selectOption("#example", "recovery/block");
  await ready();
  // Panic recovery is available on the unoptimized table only.
  await p.selectOption("#treeLevel", "none");
  await ready();
  await click("step");
  await p.selectOption("#eventFilter", "recovery");
  assert.ok(await rows.count() > 1);
  await rows.first().click();
  assert.equal(await p.isVisible("#events"), false);
  assert.deepEqual(errors, []);
  console.log("Passed trace navigation, breakpoints, branch pairs, recovery and playback width checks.");
}

(async () => {
  const browser = await chromium.launch({executablePath:process.env.CHROME_PATH});
  try { await check(browser); } finally { await browser.close(); }
})().catch(error => { console.error(error); process.exitCode = 1; });
