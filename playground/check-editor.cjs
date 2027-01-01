// Run node playground/check-editor.cjs [screenshot-directory].
const assert = require("node:assert/strict");
const {readFileSync} = require("node:fs");
const {join} = require("node:path");
const check = require("./browser-check.cjs");

check(async open => {
  const {p, ready, choose, shot} = await open();
  const click = selector => p.locator(selector).click();
  const selected = page => page.locator("#grammar").evaluate(g => g.value.slice(g.selectionStart, g.selectionEnd));
  const original = await p.inputValue("#grammar");
  const selectLine = async (page, n) => {
    await page.click("#findRule");
    await page.fill("#findTerm", String(n));
    await page.press("#findTerm", "Enter");
  };
  const big = readFileSync(join(__dirname, "../rusty_lr_parser/src/parser/parser.rustylr"), "utf8");
  const lines = big.split("\n");
  // Chromium can issue an input event for every line of one insertion.
  // Repeated notifications of the same value must leave the view intact.
  await p.fill("#grammar", big);
  assert.ok(await p.evaluate(() => {
    const before = document.querySelector("#tree p");
    for (let i = 0; i < 20; i++)
      document.querySelector("#grammar").dispatchEvent(new Event("input", {bubbles:true}));
    return before && before === document.querySelector("#tree p");
  }));
  await selectLine(p, 777);
  assert.equal(await selected(p), lines[776]);
  assert.ok(await p.inputValue("#grammar") === big);
  await p.press("#grammar", "Control+g");
  await p.fill("#findTerm", "Rule Pattern");
  await p.locator("#findResults button").first().waitFor();
  await p.press("#findTerm", "ArrowDown");
  await p.keyboard.press("Enter");
  assert.equal(await selected(p), "Pattern");
  assert.equal(await p.locator("#color mark").innerText(), "Pattern");
  const number = await p.locator("#lines").innerText();
  const patternLine = lines.findIndex(line => /^Pattern\b/.test(line)) + 1;
  assert.ok(number.split("\n").includes(String(patternLine)) && number.split("\n").length < 60);
  const size = () => p.locator("#settings").evaluate(el => el.offsetWidth);
  const width = await size();
  await p.press("#editorDivider", "ArrowRight");
  assert.equal(await size(), width + 16);
  const bar = await p.locator("#editorDivider").boundingBox();
  await p.mouse.move(bar.x + 3, bar.y + 15);
  await p.mouse.down();
  await p.mouse.move(bar.x + 105, bar.y + 15);
  await p.mouse.up();
  assert.ok(await size() > width + 80);
  await p.locator("#editorDivider").dblclick();
  assert.equal(await size(), width);
  await p.locator("#grammar").evaluate(g => { g.scrollTop = g.scrollHeight; });
  await p.waitForFunction(n => document.querySelector("#lines").textContent.endsWith(String(n)), lines.length);
  await selectLine(p, 97);
  assert.match(await selected(p), /%start/);
  await shot("editor");

  await p.fill("#input", "abc");
  await click("#reset");
  await ready();
  assert.equal(await p.inputValue("#grammar"), original);
  assert.equal(await p.innerText("#reset"), "Undo reset");
  await choose("json");
  await choose("guided/arithmetic");
  await click("#reset");
  assert.equal(await p.inputValue("#grammar"), big);
  assert.equal(await p.inputValue("#input"), "abc");
  await click("#reset");
  await ready();
  await p.fill("#input", "3");
  assert.equal(await p.innerText("#reset"), "Reset");

  await choose("bindings/6");
  await p.fill("#input", "word word");
  await p.locator("#input").evaluate(e => e.setSelectionRange(5,5));
  await click("#insertToken");
  await p.locator("#findResults button").filter({hasText:"comma"}).click();
  assert.equal(await p.inputValue("#input"), "word comma word");
  await p.press("#input", "Control+z");
  assert.equal(await p.inputValue("#input"), "word word");
  await click("#diagram");
  await click("#ruleSource");
  assert.equal(await selected(p), "Words");

  // Test a last-line declaration whose offsets differ in UTF-8 and UTF-16.
  const prefix = "// 한글 · 😀\n".repeat(900);
  await p.fill("#grammar", prefix + "%start S;\nS: 'a'; T: 'b';");
  await click("#findRule");
  await p.fill("#findTerm", "Rule T");
  await click("#findResults button");
  assert.equal(await selected(p), "T");
  await p.fill("#grammar", prefix + "%start S;\nS: Missing;");
  await p.fill("#input", "");
  await click("#run");
  await click(".problem button");
  assert.equal(await selected(p), "S: Missing;");
  await p.fill("#grammar", "x".repeat(50000));
  assert.ok(await p.locator(".code.plainText").count());
  const wide = "\t".repeat(35000) + "%start Wide; Wide: 'x';";
  await p.fill("#grammar", wide);
  await click("#findRule");
  await p.fill("#findTerm", "Rule Wide");
  await p.waitForSelector("#findResults button");
  await p.press("#findTerm", "Enter");
  assert.equal(await selected(p), "Wide");
  assert.ok(await p.locator("#grammar").evaluate(g => g.scrollLeft > 30000 && g.scrollLeft + g.clientWidth >= g.scrollWidth - 200));
  assert.ok(await p.inputValue("#grammar") === wide);
  await p.fill("#grammar", "invalid\n\nlast");
  await selectLine(p, 3);
  assert.equal(await selected(p), "last");

  const mobile = await open(390, 844);
  await mobile.choose("bindings/6");
  assert.ok(await mobile.p.isVisible("#insertToken"));
  assert.ok(await mobile.p.isVisible("#inputMode"));
  await mobile.p.click("#source summary");
  await mobile.p.fill("#grammar", big);
  await selectLine(mobile.p, 777);
  assert.equal(await selected(mobile.p), lines[776]);
  assert.ok(await mobile.p.evaluate(() => document.documentElement.scrollWidth <= innerWidth));
  console.log("Passed declaration and line jumps, resize, drafts, undo, token insertion and mobile editing.");
});
