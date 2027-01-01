"use strict";
const assert = require("node:assert/strict");
const check = require("./browser-check.cjs");

async function click(p, id) {
  await p.click(id);
  await p.waitForSelector("#caseStop", {state:"hidden"});
}

async function add(p, text) {
  if (text !== undefined) await p.fill("#caseInput", text);
  await click(p, "#caseAdd");
}

async function escape(p) {
  await p.keyboard.press("Escape");
  await p.waitForSelector("#cases", {state:"hidden"});
}

const tags = p => p.locator(".caseItem > summary strong").allTextContents();
const edit = (p, source) => p.evaluate(text => {
  grammar.value = text;
  grammar.dispatchEvent(new Event("input"));
}, source);

check(async open => {
  const {p, choose, ready, shot} = await open();
  const initial = await p.inputValue("#grammar");
  const left = initial.replace("%start", "%left '+' '*';\n%start");
  const right = left.replace("%left", "%right");
  await p.fill("#grammar", left);
  await p.selectOption("#treeLevel","grammar");
  await ready();
  await p.click("#showCases");
  assert.equal(await p.evaluate(() => document.activeElement.id), "caseInput");
  assert.ok(await p.isHidden("#caseConfirm"));
  await p.keyboard.press("Control+Enter");
  assert.ok(await p.isVisible("#cases"));
  await add(p);
  assert.ok(await p.isDisabled("#caseAdd"));
  assert.equal(await p.evaluate(() => document.activeElement.id), "caseInput");
  await add(p,"");
  await add(p,"2*2");
  assert.deepEqual(await tags(p), ["Same grouping","Both reject","Same grouping"]);
  assert.match(await p.innerText("#caseInfo"), /Start Expr · Table balanced/);
  await escape(p);
  assert.equal(await p.evaluate(() => document.activeElement.id), "showCases");
  assert.equal(await p.getAttribute("#showCases", "aria-label"), "Cases · 3 saved");
  for (const width of [781, 941, 1024, 1140, 1280, 1366]) {
    await p.setViewportSize({width, height:768});
    const aligned = await p.evaluate(() => {
      const box = id => document.querySelector(id).getBoundingClientRect();
      return box("#showCases").top === box("#subset").top &&
        box(".about").height <= Math.max(box("#showCases").height, box("#subset").height) + 1;
    });
    assert.ok(aligned, "Cases and Input guide occupy one row at " + width);
  }

  // First save pins the setting under Auto. A later Add uses that source,
  // even before the edited grammar has been run in the main viewer.
  await p.fill("#grammar", right);
  await p.click("#showCases");
  assert.deepEqual(await tags(p), Array(3).fill("Check after edits"));
  await add(p,"1+2+3");
  assert.deepEqual(await tags(p), ["Grouping changed","Both reject","Same grouping","Grouping changed"]);
  assert.equal(await p.inputValue("#caseSource"), left);
  await p.locator(".caseItem summary").first().click();
  assert.deepEqual(await p.locator(".caseItem").first().locator("li").allTextContents(), ["((2+3)*4)", "(2+(3*4))"]);
  await shot("cases");

  // A copy is its own document. Leaving it restores the original Auto setting.
  await p.locator(".caseItem").first().getByRole("button",{name:/Open copy of baseline/}).click();
  await ready();
  assert.equal(await p.inputValue("#treeLevel"), "balanced");
  assert.equal(await p.inputValue("#grammar"), left);
  assert.equal(await p.evaluate(() => trace.recovery), false);
  await p.click("#showCases");
  assert.deepEqual(await tags(p), []);
  await escape(p);
  await choose("guided/arithmetic");
  assert.equal(await p.inputValue("#treeLevel"), "grammar");
  assert.equal(await p.inputValue("#grammar"), right);
  assert.equal(await p.inputValue("#input"), "2+3*4");

  await p.click("#showCases");
  await p.locator(".caseItem summary").first().click();
  await p.locator(".caseItem").first().getByText("Remove").click();
  assert.ok(await p.evaluate(() => document.activeElement.matches(".caseItem summary")));
  assert.equal(await p.inputValue("#caseSource"), left);
  await p.click("#caseBaseline summary");
  await p.click("#caseReplace");
  await p.click("#caseKeep");
  assert.equal(await p.inputValue("#caseSource"), left);
  await p.click("#caseReplace");
  await click(p,"#caseApply");
  assert.equal(await p.inputValue("#caseSource"), right);
  assert.deepEqual(await tags(p), ["Both reject","Same grouping","Same grouping"]);
  await p.click("#caseBaseline summary");
  await p.evaluate(() => {
    window.savedParse = RustyLR.parse;
    window.requests = 0;
    RustyLR.parse = (...args) => { requests++; return savedParse(...args); };
  });
  await add(p, "a".repeat(257));
  await add(p, "a\nb");
  assert.equal(await p.evaluate(() => requests), 2);
  assert.deepEqual((await tags(p)).slice(-2), ["Inconclusive","Both reject"]);
  await p.click(".caseItem.unknown summary");
  assert.match(await p.innerText(".caseItem.unknown"), /at most 256/);
  assert.equal(await p.locator(".caseItem").last().locator("code").textContent(), '"a\\nb"');
  await escape(p);

  // Removing the selected start is inconclusive. A failed replacement
  // leaves the baseline and all witnesses intact.
  await edit(p,"%% %tokentype char; %start Other; Other: 'a';");
  await p.click("#showCases");
  await click(p,"#caseCheck");
  assert.deepEqual(await tags(p), Array(5).fill("Inconclusive"));
  await p.locator(".caseItem summary").first().click();
  assert.match(await p.locator(".caseSide").nth(1).innerText(), /Expr/);
  await p.click("#caseBaseline summary");
  await p.click("#caseReplace");
  await click(p,"#caseApply");
  assert.equal(await p.inputValue("#caseSource"), right);
  await escape(p);

  // No partial batch can replace a visible set. Even a late reply after
  // Escape and immediate reopen must leave the last complete set in place.
  await edit(p,left);
  await p.click("#showCases");
  await p.evaluate(() => {
    RustyLR.parse = (...args) => new Promise((resolve,reject) => {
      window.interrupt = args[4];
      window.finish = () => savedParse(...args.slice(0,4)).then(resolve,reject);
    });
  });
  await p.click("#caseCheck");
  await p.click("#caseStop");
  assert.ok(await p.evaluate(() => interrupt.aborted));
  assert.deepEqual(await tags(p), Array(5).fill("Check after edits"));
  await p.fill("#caseInput","7");
  await p.click("#caseAdd");
  await escape(p);
  await p.click("#showCases");
  await p.evaluate(async () => { await finish(); RustyLR.parse = savedParse; });
  assert.deepEqual(await tags(p), Array(5).fill("Check after edits"));
  await click(p,"#caseCheck");
  assert.equal((await tags(p))[2], "Grouping changed");
  await escape(p);
  await p.click("#reset");
  await ready();
  await p.click("#showCases");
  assert.equal(await p.inputValue("#caseSource"),right);
  await escape(p);
  await p.close();

  for (const width of [390,320]) {
    const {p:q,choose,shot} = await open(width,844);
    await choose("recovery/block");
    await q.click("#showCases");
    const coarse = await q.evaluate(() => matchMedia("(pointer: coarse)").matches);
    if (coarse) assert.equal(await q.evaluate(() => document.activeElement.id), "casesTitle");
    await add(q);
    if (coarse) assert.ok(await q.evaluate(() => document.activeElement.matches(".caseItem summary")));
    assert.deepEqual(await tags(q),["Both reject"]);
    await escape(q);
    await edit(q,"%% %tokentype char; %start " + await q.evaluate(() => selectedStart) + "; " +
      await q.evaluate(() => selectedStart) + ": .+;");
    await q.click("#showCases");
    await click(q,"#caseCheck");
    assert.deepEqual(await tags(q),["Now accepts"]);
    await q.click(".caseItem summary");
    if (width === 390) await shot("cases-mobile");
    await add(q, "<script>".repeat(35));
    await q.click(".caseItem.unknown summary");
    assert.equal(await q.locator("#cases script").count(), 0);
    assert.ok(await q.evaluate(() => {
      const el = document.querySelector("#cases");
      return el.scrollWidth <= el.clientWidth + 1 && document.documentElement.scrollWidth <= innerWidth;
    }));
    await q.close();
  }
  console.log("Passed per-document baselines, fixed Auto levels, order, draft safety, limits, stale batches and touch layouts.");
});
