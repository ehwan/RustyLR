// Optional offline checks for source identities, navigation and focus.
const assert = require("node:assert/strict");
const {join} = require("node:path");
const check = require("./browser-check.cjs");

check(async open => {
  const {p, choose} = await open(1440, 1024);
  const click = selector => p.click(selector);
  const escape = () => p.keyboard.press("Escape");
  const rule = async expected => {
    await p.waitForSelector("#railroad[open] #railRule");
    assert.equal(await p.inputValue("#railRule"), expected);
  };
  const picture = async name => {
    if (!process.argv[2]) return;
    await p.click("#railTitle");
    await p.mouse.move(0,0);
    await p.evaluate(() => document.fonts.ready);
    await p.locator("#railroad").screenshot({path:join(process.argv[2],name + ".png")});
  };
  const focused = () => p.evaluate(() => document.activeElement.id);
  await choose("guided/parentheses");
  await click("#diagram");
  await rule("List");
  await picture("railroad");
  await escape();

  await choose("json");
  const tree = p.locator("#tree .node[aria-keyshortcuts=D]").filter({hasText:/^Value$/}).first();
  await tree.focus();
  const position = () => p.evaluate(() => ["timeline","viewport","scale"].map(id => {
    const el = document.getElementById(id);
    return [el.value,el.scrollTop,el.scrollLeft,id === "scale" ? el.textContent : ""];
  }));
  const before = await position();
  await tree.press("d");
  await rule("Value");
  assert.ok(await p.isDisabled("#ruleBack"));
  await click("#showGraph");
  await picture("dependencies");
  assert.equal(await p.locator('#graphView g[tabindex="0"]').count(), 1);
  await p.focus('#graphView g[aria-pressed="true"]');
  await p.keyboard.press("End");
  assert.ok(await p.locator('#graphView g[tabindex="0"]').evaluate(g => g === document.activeElement));
  await p.keyboard.press("Enter");
  assert.notEqual(await p.inputValue("#railRule"), "Value");
  await click("#ruleBack");
  await rule("Value");
  assert.equal(await focused(), "railRule");
  await click(".ruleDetails summary");
  await click('#graphModes [data-view="fold"]');
  assert.ok(!await p.locator(".ruleDetails").evaluate(el => el.open));
  await p.press('#graphView g[aria-pressed="true"]', "Enter");
  assert.equal(await p.inputValue("#graphMode"), "path");
  await rule("Value");
  await click("#showRail");
  await p.locator("#railView button").filter({hasText:"Array"}).first().click();
  await rule("Array");
  await click("#showGraph");
  await click("#ruleBack");
  await rule("Value");
  await escape();
  assert.ok(await tree.evaluate(e => e === document.activeElement));
  assert.deepEqual(await position(), before);

  await choose("diagnostics/multiple");
  await click("#analyze");
  const links = p.locator(".visited .diagramLink");
  await links.last().click();
  await rule("B");
  await click("#backToAnalysis");
  assert.ok(await links.last().evaluate(e => e === document.activeElement));
  await p.locator(".visited .caseLinks button").filter({hasText:"Compare lookahead"}).click();
  await p.locator(".pairRules .diagramLink").first().click();
  await rule("A");
  await click("#ruleSource");
  await p.waitForSelector("#analysis", {state:"hidden"});
  assert.equal(await focused(), "grammar");
  assert.equal(await p.locator("#grammar").evaluate(e => e.value.slice(e.selectionStart,e.selectionEnd)), "A");

  await p.fill("#grammar", "%start S; S: A | B | C 'x'; A: 'a' 'x'; B: 'a' 'x' 'b'; C: 'a';");
  await click("#analyze");
  await click(".diagramOptions summary");
  assert.deepEqual(await p.locator(".diagramOptions button").allTextContents(), ["A","B"]);
  await p.locator(".diagramOptions button").last().click();
  await rule("B");
  await escape();
  assert.ok(await p.locator(".diagramOptions button").last().evaluate(e => e === document.activeElement));
  await escape();

  // Opening an independent preview must sever history and source links.
  await click("#diagram");
  await rule("B");
  await p.selectOption("#railRule", "A");
  assert.ok(await p.isEnabled("#ruleBack"));
  await p.setInputFiles("#grammarFile", {name:"other.rustylr", mimeType:"text/plain",
    buffer:Buffer.from("%start File; File: 'f';")});
  await p.waitForSelector("#useFile");
  await rule("File");
  assert.ok(await p.isDisabled("#ruleBack"));
  assert.ok(!await p.isVisible("#ruleSource"));
  assert.ok(!await p.isVisible("#railroad .shareView"));
  await escape();
  assert.ok((await p.inputValue("#grammar")).startsWith("%start S;"));

  // An SCC can fit in one node while its expanded view exceeds the limit.
  const chain = Array.from({length:501}, (_,i) => "R" + i + ": R" + ((i+1)%501) + " 'x' | 'a';");
  await p.fill("#grammar", "%start R0;\n" + chain.join("\n"));
  await click("#diagram");
  await click("#showGraph");
  await click("#graphModes [data-view=fold]");
  await p.press("#graphView g.component", "Enter");
  assert.match(await p.innerText("#graphView"), /exceeds 500 nodes/);
  assert.equal(await focused(), "graphView");
  await p.close();

  for (const width of [320,390,820]) {
    const mobile = await open(width, 844);
    const q = mobile.p;
    await mobile.choose("json");
    await q.click("#bindingToggle");
    await q.click("#bindDiagram");
    await q.click("#showGraph");
    await q.selectOption("#railRule", "Value");
    await q.selectOption("#graphMode", "near");
    assert.equal(await q.getAttribute('#graphModes [data-view=near]', "aria-pressed"), "true");
    assert.ok(!await q.isVisible(".ruleDetails .ruleLine"));
    assert.equal(await q.locator("#ruleInfo .ruleList").first().innerText(), "Json → Element → Value");
    assert.ok(await q.locator("#railroad").evaluate(el => el.scrollWidth <= el.clientWidth + 1));
    if (width === 390) await mobile.shot("dependencies-mobile");
    await q.click(".ruleDetails summary");
    await q.locator(".ruleDetails .ruleLine button").first().click();
    assert.ok(await q.locator(".ruleDetails").evaluate(el => el.open));
    assert.equal(await q.inputValue("#railRule"), "Object");
    await q.close();
  }
  console.log("Passed diagram entry points, source and focus restoration, history, grouping and narrow layouts.");
});
