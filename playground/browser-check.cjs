// Shared harness for optional Playwright checks against the offline page.
const assert = require("node:assert/strict");
const { join } = require("node:path");
const { pathToFileURL } = require("node:url");
const { chromium } = require("playwright");

async function run(check) {
  const browser = await chromium.launch({executablePath:process.env.CHROME_PATH});
  try {
    const errors = [];
    async function open(width = 1366, height = 768, hash = "") {
      const p = await browser.newPage({viewport:{width, height}, locale:"en-US", offline:true,
        reducedMotion:"reduce", isMobile:width <= 600, hasTouch:width <= 600});
      p.on("pageerror", error => errors.push(error.message));
      p.on("console", msg => { if (msg.type() === "error") errors.push(msg.text()); });
      p.on("request", req => { if (/^https?:/.test(req.url())) errors.push(req.url()); });
      p.setDefaultTimeout(5000);
      const ready = () => p.waitForSelector("#bindingToggle");
      const choose = async value => {
        await p.selectOption("#example", value);
        await ready();
      };
      const shot = async name => {
        if (!process.argv[2]) return;
        await p.mouse.move(0, 0);
        await p.evaluate(() => document.fonts.ready);
        await p.screenshot({path:join(process.argv[2], name + ".png"), fullPage:true});
      };
      await p.goto(pathToFileURL(join(__dirname, "index.html")).href + hash);
      await ready();
      return {p, ready, choose, shot};
    }
    await check(open);
    assert.deepEqual(errors, []);
  } finally {
    await browser.close();
  }
}

module.exports = check => run(check).catch(error => { console.error(error); process.exitCode = 1; });
