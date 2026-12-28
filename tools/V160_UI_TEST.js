// v1.6.0 browser checks (Playwright). Usage: NODE_PATH=$(npm root -g) node tools/V160_UI_TEST.js <url> [screenshot_dir]
// Needs a running app on SYNTHETIC data with Requisitions seeded: projects 2014233 (limit 4000) and 2014364 (limit 1000), orders with Supplier / stamps.
const { chromium } = require('playwright');
const [,, url, shots] = process.argv; let fails = 0; const ok = (c, m) => { console.log((c ? 'PASS ' : 'FAIL ') + m); if (!c) fails++; };
(async () => {
  const b = await chromium.launch(); const p = await (await b.newContext({ viewport: { width: 1366, height: 800 } })).newPage();
  const errs = []; p.on('pageerror', e => errs.push('PAGEERROR ' + e.message));
  await p.goto(url); await p.waitForSelector('#go_dashboard', { timeout: 60000 }); await p.waitForTimeout(4000);
  await p.click('#go_requisitions'); await p.waitForSelector('.req-sf-btn', { timeout: 30000 }); await p.waitForTimeout(3000);
  // funding capsule
  const caps = await p.$$eval('.req-budget-bar', els => els.map(e => ({ txt: e.innerText.trim(), cls: e.className, pct: getComputedStyle(e).getPropertyValue('--pct').trim(), fillW: e.querySelector('.req-budget-fill').getBoundingClientRect().width, w: e.getBoundingClientRect().width, bg: getComputedStyle(e.querySelector('.req-budget-fill')).backgroundColor, zt: getComputedStyle(e.querySelector('.req-budget-txt')).zIndex })));
  console.log(JSON.stringify(caps));
  ok(caps.length >= 2, 'two project capsules');
  for (const c of caps) { const pct = parseInt(c.txt.match(/\((\d+)%\)/)[1]); const want = pct >= 90 ? 'lvl-red' : pct >= 80 ? 'lvl-amber' : 'lvl-blue';
    ok(c.cls.includes(want) && Math.abs(c.fillW / c.w - Math.min(100, pct) / 100) < 0.03, 'capsule ' + c.txt + ' is ' + want + ' and filled to ' + Math.min(100, pct) + '%'); }
  ok(caps.some(c => c.cls.includes('lvl-blue')) && caps.some(c => c.cls.includes('lvl-amber') || c.cls.includes('lvl-red')), 'both a low and a high capsule colour are on screen');
  const c1 = caps[0];
  ok(c1 && c1.zt === '1', 'capsule text sits above the fill');
  // status filter
  const btn = await p.$eval('.req-sf-btn', e => ({ h: e.getBoundingClientRect().height, t: e.querySelector('.req-sf-label').innerText.trim() }));
  ok(btn.h === 34, 'filter button is 34px high (' + btn.h + ')'); ok(/^Status: \d+ selected/.test(btn.t), 'admin default shows count: ' + btn.t);
  await p.click('.req-sf-btn'); await p.waitForTimeout(400);
  const pan = await p.evaluate(() => { const l = document.querySelector('.req-sf-list'); const o = [...document.querySelectorAll('.req-sf-opt')].map(x => x.innerText.trim()); const r = document.querySelector('.req-sf-panel').getBoundingClientRect(); return { n: o.length, canceled: o.includes('Canceled'), pc: o.includes('PO(s) Partially Completed'), top: r.top, bg: getComputedStyle(document.querySelector('.req-sf-panel')).backgroundColor, checked: [...document.querySelectorAll('.req-sf-opt input:checked')].length, vis: r.height > 100 }; });
  ok(pan.vis && pan.n >= 15 && pan.pc && pan.canceled && pan.bg === 'rgb(255, 255, 255)', 'popover is white and lists all statuses vertically (' + pan.n + ')');
  ok(pan.checked === 10, 'Active default ticks 10 statuses (' + pan.checked + ')');
  if (shots) await p.screenshot({ path: shots + '/v160_filter.png' });
  const rowsOf = async () => (await p.locator('.req-main-table tbody tr').count());
  await p.click('.req-sf-quick [data-q=clear]'); await p.waitForTimeout(2000); const all = await rowsOf();
  ok((await p.$eval('.req-sf-btn', e => e.querySelector('.req-sf-label').innerText.trim())) === 'Status: All', 'Clear shows "Status: All"');
  await p.click('.req-sf-opt:has-text("Canceled") input'); await p.waitForTimeout(2500);
  ok((await p.$eval('.req-sf-btn', e => e.querySelector('.req-sf-label').innerText.trim())) === 'Status: 1 selected', 'ticking one shows "1 selected"');
  const one = await rowsOf(); ok(one === 1 && one < all, 'table filtered to the Canceled request (' + one + ' of ' + all + ')');
  await p.click('.req-sf-quick [data-q=active]'); await p.waitForTimeout(2500); ok((await p.$eval('.req-sf-btn', e => e.querySelector('.req-sf-label').innerText.trim())) === 'Status: 10 selected', 'Active quick action');
  await p.click('.req-sf-quick [data-q=all]'); await p.waitForTimeout(2000); ok(/Status: \d+ selected/.test(await p.$eval('.req-sf-btn', e => e.querySelector('.req-sf-label').innerText.trim())), 'All quick action ticks every status');
  await p.mouse.click(5, 300); await p.waitForTimeout(300); ok(!(await p.locator('.req-sf-panel').isVisible()), 'outside click closes the popover');
  // chip still drives it
  await p.click('.req-chip:has-text("Requested")'); await p.waitForTimeout(2500); ok((await p.$eval('.req-sf-btn', e => e.querySelector('.req-sf-label').innerText.trim())) === 'Status: 4 selected', 'chip click mirrors into the button (4 selected)');
  // detail drawer shows Supplier + lead time
  await p.click('.req-sf-btn'); await p.click('.req-sf-quick [data-q=clear]'); await p.mouse.click(5, 300); await p.waitForTimeout(2000);
  await p.fill('.req-toolbar-filters input[type=text]', 'Seed item 1'); await p.waitForTimeout(2500);
  await p.click('.req-main-table tbody tr >> nth=0'); await p.waitForTimeout(2500);
  const det = await p.evaluate(() => document.body.innerText);
  ok(/Supplier Name:\s*Fisher Scientific/.test(det) && /Supplier ID:\s*40012/.test(det) && /Lead Time \(Days\):\s*5\.5/.test(det), 'request detail shows Supplier ID / Name and Lead Time (Days) 5.5');
  if (shots) await p.screenshot({ path: shots + '/v160_detail.png' });
  // reports
  await p.reload(); await p.waitForSelector('#go_reports', { timeout: 60000 }); await p.waitForTimeout(3000); await p.click('#go_reports'); await p.waitForSelector('a.nav-link:has-text("Supplier Lead Time")', { timeout: 30000 }); await p.waitForTimeout(3000);
  await p.click('a.nav-link:has-text("Supplier Lead Time")'); await p.waitForTimeout(2500);
  await p.evaluate(() => document.querySelector('#reports-slt_range').selectize.setValue('All time')); await p.waitForTimeout(2500);
  const sm = await p.$$eval('#reports-slt_summary tbody tr', r => r.map(x => x.innerText.replace(/\s+/g, ' ').trim()));
  const dt = await p.$$eval('#reports-slt_detail tbody tr', r => r.map(x => x.innerText.replace(/\s+/g, ' ').trim()));
  console.log(sm.join('\n')); console.log(dt.join('\n'));
  ok(sm.length === 2 && sm.some(r => /VWR 9 2 /.test(r)) && sm.some(r => /Fisher Scientific 40012 1 5\.5/.test(r)), 'summary groups by supplier with orders / avg');
  ok(dt.length === 3 && dt.some(r => /0000123456 40012 Fisher Scientific Seed item 1 2026-12-01 09:00:00 2026-12-06 21:00:00 5\.5/.test(r.replace(/\t/g, ' '))), 'detail lists PO / supplier / item / stamps / lead time');
  const heads = await p.$$eval('#reports-slt_summary thead th', r => r.map(x => x.innerText.trim())); ok(['Orders', 'Avg Days', 'Median Days', 'Min Days', 'Max Days', 'Last Received'].every(h => heads.includes(h)), 'summary columns ' + heads.join('|'));
  await p.fill('input[id$=slt_q]', 'sigma'); await p.waitForTimeout(2500); ok((await p.locator('#reports-slt_detail tbody tr').count()) <= 1, 'supplier search narrows (Sigma has no completed orders)');
  await p.fill('input[id$=slt_q]', ''); await p.waitForTimeout(2000);
  ok(await p.locator('#reports-slt_csv').count() === 1 && await p.locator('#reports-slt_xlsx').count() === 1, 'CSV and Excel export buttons exist');
  const [dl] = await Promise.all([p.waitForEvent('download'), p.click('#reports-slt_xlsx')]); ok(/\.xlsx$/.test(dl.suggestedFilename()), 'Excel export downloads ' + dl.suggestedFilename());
  if (shots) await p.screenshot({ path: shots + '/v160_report.png' });
  ok(!(await p.locator('.shiny-output-error').count()), 'no output errors'); ok(errs.length === 0, 'no page errors ' + errs.join(';'));
  await b.close(); console.log(fails ? fails + ' FAILED' : 'ALL PASSED'); process.exit(fails ? 1 : 0);
})();
