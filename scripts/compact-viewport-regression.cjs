// Run against an isolated local Shiny instance with no provider credentials.
const assert = require('node:assert/strict');
const fs = require('node:fs/promises');
const path = require('node:path');
const { chromium } = require('playwright');

const url = process.env.EXCHANGE_TEST_URL || 'http://127.0.0.1:4899/';
const screenshotDir = process.env.EXCHANGE_TEST_SCREENSHOTS;
const measureOnly = process.argv.includes('--measure-only');
const quotaText = "The provider's request allowance has been reached. Saved rates remain available until the quota resets.";

async function geometry(page) {
  return page.evaluate(() => {
    const w = document.querySelector('#workspace');
    const row = document.querySelector('.analysis-grid');
    const rect = selector => {
      const b = document.querySelector(selector).getBoundingClientRect();
      return { top: b.top, bottom: b.bottom, height: b.height };
    };
    return {
      viewport: [innerWidth, innerHeight], dpr: devicePixelRatio, scroll: w.scrollTop,
      fitted: row.classList.contains('is-viewport-fit'),
      space: Math.floor(w.clientHeight - (row.getBoundingClientRect().top - w.getBoundingClientRect().top + w.scrollTop) - 16),
      row: rect('.analysis-grid'), intro: rect('.intro-row'), notice: rect('#data_notice'), rates: rect('#rate_cards'),
      chart: rect('#comparison_chart'), map: rect('#world_map'),
      chartFooter: rect('.chart-accessible'), mapFooter: rect('.map-date'), width: document.documentElement.scrollWidth
    };
  });
}

(async () => {
  const browser = await chromium.launch();
  try {
    if (screenshotDir) await fs.mkdir(screenshotDir, { recursive: true });
    const sizes = measureOnly ? [{width:1536,height:784,dpr:1.25}] : [
      {width:1920,height:980,dpr:1}, {width:1536,height:784,dpr:1.25},
      {width:1366,height:768,dpr:1}, {width:1280,height:720,dpr:1},
      {width:1280,height:650,dpr:1.5}, {width:390,height:844,dpr:1}
    ];
    for (const size of sizes) {
      const page = await browser.newPage({ viewport: {width:size.width,height:size.height}, deviceScaleFactor:size.dpr });
      await page.route(/https:\/\/[^/]*(?:clarity\.ms|google-analytics\.com|googletagmanager\.com)\//, r => r.abort());
      await page.goto(url + '?base=USD&compare=GBP,HUF,RUB,CNY,EUR,DKK&metric=index&period=30#explore');
      await page.waitForFunction(() => document.querySelectorAll('.rate-card:not(.rate-placeholder)').length === 6 && document.querySelector('.data-notice.warning'), null, {timeout:45000});
      // The no-key local warning has the same markup as the quota error; use
      // the exact production incident text without making any API requests.
      await page.evaluate(text => { document.querySelector('.data-notice.warning span').textContent = text; }, quotaText);
      for (const theme of ['dark','light']) {
        await page.evaluate(theme => { document.documentElement.dataset.theme = theme; }, theme);
        await page.waitForTimeout(900);
        const g = await geometry(page);
        console.log(`${size.width}x${size.height}@${size.dpr}, ${theme}, six + quota: ${JSON.stringify(g)}`);
        if (screenshotDir) await page.screenshot({path:path.join(screenshotDir,`${measureOnly?'before':'after'}-${size.width}x${size.height}-${theme}.png`)});
        if (!measureOnly) {
          assert.equal(g.width,size.width,'No horizontal overflow');
          assert.equal(g.scroll,0,'Initial scroll position should be at the top');
          if (size.width > 1000 && size.height >= 720) {
            assert(g.fitted, 'Primary panel should fit a typical desktop viewport');
            assert(g.row.bottom <= size.height-8,'Both primary panels should fit');
            assert(g.chartFooter.bottom <= g.row.bottom+1 && g.mapFooter.bottom <= g.row.bottom+1,'Controls must not be clipped');
            assert(g.chart.height >= 150 && g.map.height >= 155,'Plot and map must remain usable');
          } else {
            assert(g.chartFooter.bottom <= g.row.bottom+1 && g.mapFooter.bottom <= g.row.bottom+1,'Narrow or very short views must retain reachable controls');
            if (size.width > 1000) assert(g.row.height < 600,'A short desktop fallback must not expand to the tall default figures');
          }
        }
      }
      if (!measureOnly && size.dpr === 1.25) {
        await page.evaluate(() => { document.querySelector('#data_notice').style.display = 'none'; });
        await page.waitForTimeout(400);
        const g = await geometry(page);
        assert(g.fitted && g.row.bottom <= size.height-8, 'Removing the incident banner must preserve fitting');
        await page.evaluate(() => { document.querySelector('#data_notice').style.removeProperty('display'); });
        await page.waitForTimeout(400);
        assert((await geometry(page)).fitted, 'Restoring the incident banner must not reintroduce overflow');
      }
      await page.close();
    }
  } finally { await browser.close(); }
})().catch(e => { console.error(e); process.exitCode=1; });
