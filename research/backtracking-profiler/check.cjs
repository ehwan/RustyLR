// Run with Playwright and Chromium available. The page itself has no dependencies.
const { chromium } = require('playwright');
const assert = require('node:assert/strict');
const { pathToFileURL } = require('node:url');
const path = require('node:path');

async function check(browser, width) {
  const page = await browser.newPage({ viewport: { width, height: 900 }, offline: true });
  const errors = [];
  page.on('pageerror', e => errors.push(e.message));
  await page.goto(pathToFileURL(path.join(__dirname, 'preference.html')).href);
  assert.equal(await page.getAttribute('html', 'lang'), 'en');
  assert(await page.isHidden('#totals'));
  assert.equal(await page.textContent('#status'), 'No preference');
  await page.click('[data-mix="40"]');
  await page.click('#reduce');
  assert.match(await page.textContent('#finding'), /conflicts with your preferred reading/);
  await page.click('#clearMix');
  assert(await page.isHidden('#totals'));
  assert.equal(JSON.parse(await page.textContent('#result')).first_role_of_x, 'direct_declarator');
  const tested = await page.evaluate(() => {
    const el = id => document.getElementById(id);
    let tests = 0;
    for (const mode of ['first', 'all']) {
      el(mode).click();
      for (let a = 0; a <= 100; a++) {
        el('mix').value = String(a);
        el('mix').dispatchEvent(new Event('input'));
        const [s, r] = mode === 'first' ? [100 - a, 2 * a] : [100 + 2 * a, 200];
        if (el('sumS').textContent !== String(s) || el('sumR').textContent !== String(r)) {
          throw Error(mode + ' at ' + a);
        }
        const text = el('finding').textContent;
        if (!text.startsWith(s === r ? 'Both' : s < r ? 'Shift' : 'Reduce')) throw Error(text);
        if (text.includes('conflicts') !== (s < r)) throw Error(text);
        tests++;
      }
    }
    return tests;
  });
  assert.equal(tested, 202);
  await page.click('#shift');
  assert.equal(JSON.parse(await page.textContent('#result')).first_role_of_x, 'type_specifier');
  await page.click('#reset');
  assert.equal(await page.textContent('#status'), 'No preference');
  assert.equal(JSON.parse(await page.textContent('#result')).first_role_of_x, null);
  assert(await page.isVisible('#totals'));
  await page.reload();
  await page.click('[data-mix="40"]');
  await page.click('#reduce');
  assert(await page.evaluate(() => document.documentElement.scrollWidth <= innerWidth));
  assert.deepEqual(errors, []);
  if (process.argv[2] && width === 1366) await page.screenshot({ path: process.argv[2], fullPage: true });
  console.log('PASS', width, tested, 'mix/mode combinations, choices and resets');
  await page.close();
}

(async () => {
  const browser = await chromium.launch({ headless: true });
  try {
    for (const width of [1366, 375]) await check(browser, width);
  } finally {
    await browser.close();
  }
})().catch(e => { console.error(e); process.exitCode = 1; });
