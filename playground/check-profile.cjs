// Run offline with Playwright installed. Optionally pass a screenshot directory.
const assert = require("node:assert/strict");
const path = require("node:path");
const { pathToFileURL } = require("node:url");
const { chromium } = require("playwright");
const home = pathToFileURL(path.join(__dirname, "index.html")).href;

async function check(browser, width) {
  const page = await browser.newPage({ viewport: { width, height: 960 }, offline: true, reducedMotion: "reduce" });
  const errors = [];
  page.on("pageerror", e => errors.push(e.message));
  page.on("console", m => { if (m.type() === "error") errors.push(m.text()); });
  // Exercise the copy action without touching the system clipboard.
  await page.addInitScript(() => Object.defineProperty(navigator, "clipboard", {
    value: {writeText: async s => { window.copied = s; }}
  }));
  page.setDefaultTimeout(8000);
  const shot = name => process.argv[2] && page.screenshot({path: path.join(process.argv[2], name + "-" + width + ".png")});
  const fits = () => page.evaluate(() => {
    const d = document.getElementById("dfsProfile");
    return d.scrollWidth <= d.clientWidth && document.documentElement.scrollWidth <= innerWidth;
  });
  await page.goto(home + "#profile");
  await page.waitForSelector("#profileVisits .reading");
  const grammar = await page.inputValue("#grammar");
  assert.equal(await page.locator(".reading").count(), 2);
  assert.equal(await page.locator("#profileVisit option").count(), 3);
  assert.match(await page.textContent("#profileStatus"), /No workload/);
  assert.match(await page.textContent("#profileHint"), /Spec\+ → Spec\+\?/);
  assert.match(await page.textContent("#profileSearch"), /Generated from this grammar/);
  assert.deepEqual(await page.locator("#profileExamples strong").allTextContents(), ["Shift only", "Reduce only", "Both"]);
  assert.deepEqual(await page.locator("#profileExamples code").allTextContents(), ['"ixp"', '"ixa"', '"ix"']);
  assert.deepEqual(await page.locator("#profileExamples mark").allTextContents(), ["x", "x", "x"]);
  assert.deepEqual(await page.locator(".reading .listItems").allTextContents(), ['["i", "x"]', '["i"]']);
  assert.deepEqual(await page.locator(".reading .listLabel small").allTextContents(), ["2 items", "1 item"]);
  assert.deepEqual(await page.locator(".reading .groupText").allTextContents(), ['End "x"']);
  assert.deepEqual(await page.locator(".reading mark").allTextContents(), ["x", "x"]);
  assert.equal(await page.locator(".reading .listItems mark").getAttribute("title"), "Spec+[1] · [1..2)");
  assert.equal(await page.locator(".reading[aria-pressed=true]").count(), 0);
  assert(await fits());
  await shot("profile");
  const examples = page.locator("#profileExamples button");
  await examples.first().click();
  assert.match(await page.textContent("#profileVisits"), /First failure at token 2 \("p"\)/);
  assert.equal(await page.locator(".reading").count(), 0);
  await page.click("#profileNext");
  assert.match(await page.textContent("#profileVisits"), /First failure at token 2 \("a"\)/);
  assert.equal(await page.textContent(".outcome .groupText"), 'End "xa"');
  assert.equal(await page.textContent(".outcome .groupText mark"), 'x');
  await page.click("#profilePrev");
  assert.equal(await examples.first().getAttribute("aria-pressed"), "true");
  await examples.last().click();
  const fields = page.locator("#profileInputs input");
  await fields.nth(0).fill("0");
  assert.match(await page.textContent("#profileStatus"), /whole weight/);
  assert(await page.isDisabled("#previewEdit"));
  await fields.nth(1).fill("40");
  await fields.nth(2).fill("60");
  const totals = () => page.locator("#profileWork .weighted > *").allTextContents();
  assert.deepEqual(await totals(), ["Weighted", "840", "860", "920"]);
  await page.locator(".reading").nth(1).click();
  assert(await page.isVisible(".profileWarning"));
  await page.mouse.move(0,0);
  assert(await fits());
  await shot("weighted");
  await page.click("#previewEdit");
  await page.waitForSelector("#editWork tfoot");
  assert.match(await page.textContent("#editStatus"), /Generated examples/);
  assert.deepEqual(await page.locator("#editWork tfoot td").allTextContents(), ["840 → 860+20", "920 → 920", ""]);
  assert.equal(await page.textContent("#editChange"), "First result changed");
  assert.deepEqual(await page.locator("#editReadings .moved").allTextContents(), ["Result 1 · was #2", "Result 2 · was #1"]);
  assert.match(await page.locator("#editReadings code").nth(2).textContent(), /Spec\+\? \["i"\] End "x"/);
  assert(await fits());
  await shot("preview");
  await page.locator("#editWork button").nth(1).click();
  assert.equal(await page.textContent("#editInput"), 'Input 2 · "ixp"');
  assert.equal(await page.textContent("#editChange"), "Same results and order");
  await page.keyboard.press("Escape");
  assert(await page.isVisible("#previewEdit"));
  assert.equal(await page.locator(".reading[aria-pressed=true]").count(), 1);
  await page.click(".copyChoice");
  assert.match(JSON.parse(await page.evaluate(() => window.copied)).preferred_action, /Reduce/);
  await fields.nth(1).fill("20");
  await fields.nth(2).fill("80");
  assert.deepEqual(await totals(), ["Weighted", "820", "780", "860"]);
  assert(await page.isHidden(".profileWarning"));
  await page.click("#compareCases");
  assert.equal(await page.locator(".reading[aria-pressed=true]").count(), 1);
  await page.click(".profileLines button");
  assert.equal(await page.locator("#grammar").evaluate(g => g.value.slice(g.selectionStart, g.selectionEnd)), "Spec+");
  await page.click("#profile");
  assert.equal(await page.locator(".reading[aria-pressed=true]").count(), 1);
  await page.click("#clearWeights");
  assert.equal(await page.locator(".reading[aria-pressed=true]").count(), 1);
  await page.click(".clearChoice");
  assert.equal(await page.textContent("#profileVisits output"), "No preference");
  await page.locator(".reading").first().click();
  assert.match(await page.textContent("#profileHint"), /current order already/);
  assert.equal(await page.textContent("#profileHint .listEdit"), "Spec+ → Spec+?");
  await page.click("#restoreInputs");
  await page.waitForSelector(".reading");
  assert.equal(await fields.count(), 1);
  assert.equal(await examples.count(), 1);
  await fields.first().fill("5");
  await page.click("#profileFind");
  await page.waitForSelector(".reading");
  assert.equal(await fields.count(), 3);
  assert.equal(await fields.first().inputValue(), "");
  await page.click("#restoreInputs");
  await page.waitForSelector(".reading");
  assert.equal(await fields.first().inputValue(), "5");
  await page.click("#addCase");
  assert(await page.isHidden("#profileReport"));
  await page.locator("#profileInputs textarea").last().fill("ix");
  await page.click("#compareCases");
  await page.waitForSelector(".reading");
  await page.locator(".reading").first().click();
  await page.click("#profileNext");
  await page.locator(".reading").last().click();
  assert.match(await page.textContent("#profileHint"), /Preferences differ/);
  await page.keyboard.press("Escape");
  assert.equal(await page.inputValue("#grammar"), grammar);
  assert.equal(await page.inputValue("#input"), "ix");
  const tree = page.locator("#tree .node");
  assert.deepEqual(await tree.allTextContents(), ["S", "Spec+", "Spec", "i", "Spec", "x", "End"]);
  const labels = page.locator("#paths .path code");
  assert.deepEqual(await labels.allTextContents(), ['["i", "x"] ε', '["i"] x']);
  await tree.nth(1).focus();
  assert.match(await page.textContent("#inspect"), /Spec\+ \["i", "x"\]/);
  await tree.nth(4).click();
  assert.equal(await page.locator("#tree .current").textContent(), "Spec");
  assert.equal(await page.inputValue("#timeline"), "5");
  // Start after editing a grammar, without running a manual parse first.
  if (!await page.isVisible("#grammar")) await page.click("#source > summary");
  await page.fill("#grammar", "%start Plain; %start Root; Plain: 'z'; Root: 'a' 'b' | Piece 'a' 'c' | 'a' | Piece 'a'; Piece: ;");
  await page.fill("#input", "");
  await page.click("#profile");
  await page.waitForSelector("#profileStart");
  await page.selectOption("#profileStart", "Root");
  await page.waitForSelector("#profileExamples button");
  assert.deepEqual(await page.locator("#profileExamples code").allTextContents(), ['"ab"', '"ac"', '"a"']);
  await page.selectOption("#profileStart", "Plain");
  await page.waitForSelector("#profileMessage h3");
  assert.match(await page.textContent("#profileMessage"), /within the search limits/);
  assert(await page.isHidden("#profileReport"));
  await page.keyboard.press("Escape");

  // Reopen a generated case with explicit frequencies. Intent is local.
  await page.goto(home + "?second#profile");
  await page.waitForSelector(".reading");
  for (const [i, n] of ["0", "40", "60"].entries()) await fields.nth(i).fill(n);
  await page.locator(".reading").first().click();
  await examples.first().click();
  await page.click("#shareProfile");
  await page.waitForSelector("#copyLink:enabled");
  const url = await page.inputValue("#viewUrl");
  const target = JSON.parse(new URLSearchParams(new URL(url).hash.slice(1)).get("target"));
  assert.deepEqual(target.inputs, ["ix", "ixp", "ixa"]);
  assert.deepEqual(target.weights, [0, 40, 60]);
  assert.equal(target.focus.sample, 1);
  assert.equal(target.generated, true);
  assert(!url.includes("preferred_action"));
  await page.goto(home);
  await page.goto(url);
  await page.waitForSelector("#profileWork .weighted");
  assert.deepEqual(await totals(), ["Weighted", "840", "860", "920"]);
  assert.equal(await examples.first().getAttribute("aria-pressed"), "true");
  await examples.last().click();
  assert.equal(await page.textContent("#profileVisits output"), "No preference");
  // Restore the exact preview, switch rows and open an independent copy.
  await page.click("#previewEdit");
  await page.waitForSelector("#editWork tfoot");
  await page.locator("#editWork button").nth(2).click();
  await page.click("#shareProfile");
  await page.waitForSelector("#copyLink:enabled");
  const previewUrl = await page.inputValue("#viewUrl");
  await page.click("#commandMode");
  await page.waitForSelector("#copyCommand:enabled");
  const command = await page.inputValue("#viewCommand");
  assert.ok(command.includes("--preview='Spec+'") && command.includes("--weights 0,40,60"), command);
  await page.goto(home);
  await page.goto(previewUrl);
  await page.waitForSelector("#editWork tfoot");
  assert.equal(await page.textContent("#editInput"), 'Input 3 · "ixa"');
  await page.locator("#editWork button").first().click();
  await page.locator("#editReadings button").last().click();
  await page.waitForSelector("#tree .current");
  assert.equal(await page.inputValue("#grammar"), grammar.replace("Spec+", "Spec+?"));
  assert.equal(await page.inputValue("#input"), "ix");
  assert.equal(await page.inputValue("#treeLevel"), "none");
  assert.equal(await page.locator("#paths .path code").first().textContent(), '["i"] x');
  // Source byte offsets must ignore lookalikes in comments and Rust actions.
  const scoped = "// Spec+ 🦀\n%start S; S: '🦀' Spec+ End | '🦑' Spec+ End { \"Spec+\" }; Spec: 'i' | 'x'; End: 'x' | ;";
  if (!await page.isVisible("#grammar")) await page.click("#source > summary");
  await page.fill("#grammar", scoped);
  await page.fill("#input", "🦑ix");
  await page.click("#profile");
  await page.waitForSelector("#previewEdit");
  await page.click("#previewEdit");
  await page.waitForSelector("#editWork button");
  assert.equal(await page.locator("#editLocation option").count(), 3);
  await page.selectOption("#editLocation", "1");
  await page.waitForSelector("#editResults:not([hidden])");
  assert.equal(await page.textContent("#editChange"), "Same results and order");
  await page.selectOption("#editLocation", "");
  await page.selectOption("#editLocation", "2");
  await page.waitForSelector("#editResults:not([hidden])");
  assert.equal(await page.textContent("#editChange"), "First result changed");
  assert(await fits());
  await page.locator("#editReadings button").last().click();
  assert.equal(await page.inputValue("#grammar"), scoped.replace("'🦑' Spec+", "'🦑' Spec+?"));
  assert.equal(await page.inputValue("#input"), "🦑ix");
  if (width === 1440) {
    for (const size of [320, 390, 511, 781, 1140, 1280, 1440]) {
      await page.setViewportSize({width:size, height:768});
      const fitsEditor = await page.evaluate(() => {
        const run = document.getElementById("run"), profile = document.getElementById("profile");
        return run.scrollWidth <= run.clientWidth && run.offsetTop === profile.offsetTop &&
          profile.getBoundingClientRect().right <= document.querySelector(".editor").getBoundingClientRect().right &&
          document.documentElement.scrollWidth <= innerWidth;
      });
      assert.ok(fitsEditor, "The editor actions fit at width " + size);
    }
  }
  assert.deepEqual(errors, []);
  console.log("PASS profile at width", width);
  await page.close();
}

(async () => {
  const browser = await chromium.launch({ headless: true, executablePath: process.env.CHROME_PATH });
  try {
    for (const width of [1440, 375]) await check(browser, width);
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
