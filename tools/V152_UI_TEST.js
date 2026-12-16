// v1.5.2 browser checks (Playwright): Find a vial box + result card + jump/pulse, Recent activity range/person filters.
// Usage: NODE_PATH=$(npm root -g) node tools/V152_UI_TEST.js <admin_url> <member_url> [screenshot_dir]
// Needs SYNTHETIC data with tools/make_test_data.R + make_test_tanks.R and Usage rows seeded as in the CHANGELOG (admin x3 incl. 2 today, bob 3 days ago, alice 40 days ago, tank 1).
const { chromium } = require('playwright');
const [,, adminUrl, memberUrl, shots] = process.argv; let fails = 0; const ok = (c, m) => { console.log((c ? 'PASS ' : 'FAIL ') + m); if (!c) fails++; };
(async () => {
  const b = await chromium.launch();
  const open = async (url) => { const ctx = await b.newContext({ viewport: { width: 1366, height: 768 } }); const p = await ctx.newPage(); p.errs = []; p.on('pageerror', e => p.errs.push(e.message)); await p.goto(url); await p.waitForSelector('#go_dashboard', { timeout: 60000 }); await p.waitForTimeout(4000); return p; };
  const shot = async (p, n) => { if (shots) await p.screenshot({ path: `${shots}/${n}.png` }); };
  const logRows = (p) => p.$$eval('#ln2_1-log_m tbody tr', r => r.map(x => x.innerText.replace(/\s+/g, ' ').trim()));
  const pick = async (p, id, v) => { await p.evaluate(([i, x]) => { const e = document.getElementById(i); if (e.selectize) e.selectize.setValue(x); else { e.value = x; $(e).trigger('change'); } }, [id, v]); await p.waitForTimeout(1800); };
  // ============ admin ============
  let p = await open(adminUrl); await p.click('#go_ln2_1'); await p.waitForSelector('.ln2-slot', { timeout: 30000 }); await p.waitForTimeout(2500);
  const sb = '.ln2-nv-r2r .ln2-sbox input';
  ok(await p.locator('.ln2-sbox .ln2-sicon svg').isVisible(), 'search: magnifier prefix icon visible');
  const css0 = await p.$eval(sb, e => { const c = getComputedStyle(e); return [c.borderTopColor, c.boxShadow, c.paddingLeft]; });
  ok(css0[0] === 'rgb(203, 213, 225)' && css0[1] === 'none' && parseInt(css0[2]) >= 28, 'search: light-gray border, left padding for icon ' + css0.join(' | '));
  ok(!(await p.locator('.ln2-sclear').isVisible()), 'search: x hidden while empty');
  await p.focus(sb); await p.waitForTimeout(400);
  const css1 = await p.$eval(sb, e => { const c = getComputedStyle(e); return [c.borderTopColor, c.boxShadow]; });
  ok(css1[0] === 'rgb(30, 58, 138)' && /rgba?\(30, 58, 138/.test(css1[1]), 'search: deep-blue border + glow on focus ' + css1.join(' | '));
  await shot(p, 'search_focus');
  await p.fill(sb, 'Kasumi'); await p.waitForSelector('.ln2-pop .ln2-pop-row', { timeout: 15000 });
  ok(await p.locator('.ln2-sclear').isVisible(), 'search: x visible once there is text');
  const head = await p.$eval('.ln2-pop-head', e => e.innerText); const nHit = parseInt(head);
  ok(nHit > 0 && /found across all tanks/.test(head), 'popover: hit count "' + head + '"');
  const row0 = await p.$eval('.ln2-pop-row', e => e.innerText.replace(/\s+/g, ' '));
  ok(/Kasumi/.test(row0) && /P\s?5/.test(row0) && /Rack [A-G] · Box \d+ · Slot [A-I]\d/.test(row0), 'popover row: name + P + position (' + row0 + ')');
  const pc = await p.$eval('.ln2-pop', e => { const c = getComputedStyle(e); return [c.backgroundColor, c.boxShadow !== 'none']; }); ok(pc[0] === 'rgb(255, 255, 255)' && pc[1], 'popover: white card with shadow');
  ok(await p.evaluate(() => { const r = document.querySelector('.ln2-pop').getBoundingClientRect(); const t = document.elementFromPoint(r.left + r.width / 2, r.top + 30); return !!t.closest('.ln2-pop'); }), 'popover is on top (not clipped by the header bar)');
  await shot(p, 'popover');
  const target = await p.$$eval('.ln2-pop-row', r => { const x = r[Math.min(2, r.length - 1)]; return x.innerText.replace(/\s+/g, ' ') + ' @' + x.getAttribute('data-k'); }); const m = target.match(/Rack ([A-G]) · Box (\d+) · Slot [A-I]\d @(\d+)/);
  await p.locator('.ln2-pop-row').nth(Math.min(2, (await p.locator('.ln2-pop-row').count()) - 1)).click(); await p.waitForTimeout(250);
  let pulsed = false; for (let i = 0; i < 25 && !pulsed; i++) { pulsed = await p.evaluate(k => { const e = document.querySelector('.ln2-slotgrid .ln2-slot.is-pulse'); return !!e && e.getAttribute('data-k') === k; }, m[3]); if (!pulsed) await p.waitForTimeout(100); }
  ok(pulsed, 'jump: target slot ' + m[3] + ' pulses'); await shot(p, 'pulse');
  const onBox = await p.evaluate(() => { const t = document.querySelector('.ln2-map-title'); return t ? t.innerText.replace(/\s+/g, ' ') : ''; });
  ok(onBox.includes('Rack ' + m[1] + ' / Box ' + m[2]), 'jump: box map shows Rack ' + m[1] + ' / Box ' + m[2] + ' (' + onBox + ')');
  ok(await p.locator('.ln2-sbox.is-closed').count() === 1 && !(await p.locator('.ln2-pop').isVisible()), 'popover closes after a pick');
  ok(await p.inputValue(sb) === 'Kasumi', 'search text stays after the jump');
  await p.click('.ln2-sclear'); await p.waitForTimeout(1500);
  ok(await p.inputValue(sb) === '' && await p.locator('.ln2-pop').count() === 0, 'x clears the box and removes the card');
  await p.fill(sb, 'zzzzqq'); await p.waitForSelector('.ln2-pop-empty', { timeout: 10000 }); ok(true, 'popover: "No vial matches" for a miss'); await p.fill(sb, '');
  // ---- Recent activity ----
  const hdr = await p.$eval('.ln2-map-side .ln2-sub-log', e => { const r = x => { const b = x.getBoundingClientRect(); return [Math.round(b.top), Math.round(b.left), Math.round(b.width)]; }; const s = [...e.querySelectorAll('.selectize-control')].map(r); return { title: e.innerText.split('\n')[0].trim(), hint: !!e.querySelector('.ln2-hint'), sel: s, h: Math.round(e.getBoundingClientRect().height), sw: e.scrollWidth, cw: e.clientWidth }; });
  ok(hdr.title === 'Recent activity' && !hdr.hint, 'header: title without the truncated hint');
  ok(hdr.sel.length === 2 && hdr.sel[0][1] < hdr.sel[1][1] && Math.abs(hdr.sel[0][0] - hdr.sel[1][0]) <= 2 && hdr.h <= 40 && hdr.sw <= hdr.cw + 1, 'header: title + time dropdown (left) + person dropdown on one line ' + JSON.stringify(hdr));
  ok(await p.inputValue('#ln2_1-log_rng_sel_m') === '7d', 'time range defaults to Last 7 days');
  ok(JSON.stringify(await p.evaluate(() => Object.values(document.getElementById('ln2_1-log_rng_sel_m').selectize.options).map(x => x.label))) === JSON.stringify(['Today', 'Last 7 days', 'Last 30 days', 'All time']), 'time range options');
  ok(await p.inputValue('#ln2_1-log_who_sel_m') === 'admin', 'person defaults to me (admin)');
  let rows = await logRows(p); ok(rows.length === 2 && /Put In: Seed B/.test(rows[0]) && /Take Out: Seed A/.test(rows[1]), 'admin/7d: newest first (14:30 then 09:10): ' + JSON.stringify(rows)); await shot(p, 'activity_admin');
  ok(await p.locator('.ln2-lognote').count() === 0, 'no fallback notice when I have entries');
  ok(await p.locator('#ln2_1-log_m a.ln2-goslot').first().getAttribute('title') !== null, 'position link has a hover tooltip');
  await pick(p, 'ln2_1-log_rng_sel_m', '30d'); rows = await logRows(p); ok(rows.length === 3 && /Seed D/.test(rows[2]), 'admin/30d adds the 20-day-old entry last: ' + rows.length);
  await pick(p, 'ln2_1-log_who_sel_m', ''); rows = await logRows(p); ok(rows.length === 4 && /Seed B/.test(rows[0]) && /Seed C/.test(rows[2]) && /Seed D/.test(rows[3]), 'Everyone/30d: 4 rows, still newest first: ' + JSON.stringify(rows.map(r => r.slice(0, 40))));
  await pick(p, 'ln2_1-log_rng_sel_m', 'today'); rows = await logRows(p); ok(rows.length === 2, 'Everyone/Today: 2 rows');
  await pick(p, 'ln2_1-log_rng_sel_m', 'all'); rows = await logRows(p); ok(rows.length === 5 && /Seed E/.test(rows[4]), 'Everyone/All time: 5 rows, oldest last');
  await pick(p, 'ln2_1-log_who_sel_m', 'bob'); rows = await logRows(p); ok(rows.length === 1 && /Seed C/.test(rows[0]), 'person = bob: his entry only');
  await pick(p, 'ln2_1-log_rng_sel_m', 'today'); rows = await logRows(p); ok(rows.length === 1 && /No entries/.test(rows[0]), 'explicit person with nothing in range: empty message, no silent switch');
  ok(await p.inputValue('#ln2_1-log_who_sel_m') === 'bob', 'explicit person is kept');
  // List tab copy mirrors the same filters
  await p.click('.ln2-tabbtn:has-text("List")'); await p.waitForTimeout(1500);
  ok(await p.inputValue('#ln2_1-log_rng_sel') === 'today' && await p.inputValue('#ln2_1-log_who_sel') === 'bob', 'List tab filters mirror the Box map ones');
  ok(p.errs.length === 0, 'no page errors (admin): ' + p.errs.join(' ; ')); await p.context().close();
  // ============ member (alice) ============
  p = await open(memberUrl); await p.click('#go_ln2_1'); await p.waitForSelector('.ln2-slot', { timeout: 30000 }); await p.waitForTimeout(2500);
  ok(await p.inputValue('#ln2_1-log_who_sel_m') === '', 'alice/7d: no own entries -> falls back to Everyone');
  rows = await logRows(p); ok(rows.length === 3 && /Seed B/.test(rows[0]), 'fallback list shows the lab: ' + rows.length + ' rows'); ok(/no entries in the last 7 days - showing Everyone/.test(await p.$eval('.ln2-lognote', e => e.innerText)), 'light fallback notice shown'); await shot(p, 'activity_fallback');
  await pick(p, 'ln2_1-log_rng_sel_m', 'all'); ok(await p.inputValue('#ln2_1-log_who_sel_m') === 'alice', 'alice/All time: default flips to her'); rows = await logRows(p); ok(rows.length === 1 && /Seed E/.test(rows[0]) && await p.locator('.ln2-lognote').count() === 0, 'only her entry, notice gone');
  await pick(p, 'ln2_1-log_rng_sel_m', '7d'); ok(await p.inputValue('#ln2_1-log_who_sel_m') === '' && await p.locator('.ln2-lognote').count() === 1, 'back to 7d: fallback again');
  await pick(p, 'ln2_1-log_who_sel_m', 'admin'); rows = await logRows(p); ok(rows.length === 2, 'can still pick another member');
  ok(p.errs.length === 0, 'no page errors (member): ' + p.errs.join(' ; ')); await b.close();
  console.log(fails ? fails + ' FAILED' : 'ALL PASSED'); process.exit(fails ? 1 : 0);
})();
