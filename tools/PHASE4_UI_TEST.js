// Phase 4 browser checks (Playwright). Usage: NODE_PATH=$(npm root -g) node tools/PHASE4_UI_TEST.js <url> <admin|member> [screenshot_dir]
// Needs a running app on SYNTHETIC test data (tools/make_test_data.R + tools/make_test_tanks.R). Prints PASS/FAIL lines, exit code 1 on any FAIL.
const { chromium } = require('playwright');
const [,, url, role, shots] = process.argv; const admin = role === 'admin';
let fails = 0; const ok = (c, m) => { console.log((c ? 'PASS ' : 'FAIL ') + m); if (!c) fails++; };
(async () => {
  const b = await chromium.launch(); const ctx = await b.newContext({ viewport: { width: 1366, height: 768 } }); const p = await ctx.newPage();
  const errs = []; p.on('console', m => { if (m.type() === 'error') errs.push(m.text() + ' ' + (m.location().url || '')); }); p.on('pageerror', e => errs.push('PAGEERROR ' + e.message));
  const shot = async n => { if (shots) await p.screenshot({ path: `${shots}/${role}_${n}.png` }); };
  const go = async (id) => { await p.click('#' + id); await p.waitForTimeout(2500); };
  const txt = () => p.evaluate(() => document.querySelector('#main_page').innerText);
  await p.goto(url); await p.waitForSelector('#go_dashboard', { timeout: 60000 }); await p.waitForTimeout(6000);

  // ---- Dashboard -------------------------------------------------------------------------------------------------
  let t = await txt(); await shot('dashboard');
  ok(!/Inventory and purchasing overview/.test(t), 'dashboard: no duplicate subtitle');
  if (admin) { ok(/Action Items/.test(t) && /Open requests/.test(t) && /Due \/ expiry/.test(t) && /Missing locations/.test(t), 'admin dashboard: one Action Items card with 4+ rows'); ok(/Current project budgets/.test(t), 'admin dashboard: budgets visible'); ok(await p.locator('.p4-action-row').count() >= 4, 'admin dashboard: action rows are buttons'); }
  else { ok(!/Due \/ expiry/.test(t) && !/Missing locations/.test(t) && !/Current project budgets/.test(t), 'member dashboard: admin cards hidden'); ok(/My active requests/.test(t) && /My LN2 Boxes/.test(t) && /My Requisitions/.test(t), 'member dashboard: My active requests / My LN2 Boxes / My Requisitions'); }

  // ---- Find ------------------------------------------------------------------------------------------------------
  await go('go_inventory'); await p.waitForSelector('#inventory-all_table table', { timeout: 30000 }); t = await txt(); await shot('find');
  const heads = await p.$$eval('#inventory-all_table .dataTables_scrollHead thead th', e => e.filter(x => x.offsetParent).map(x => x.innerText.trim()));
  ok(JSON.stringify(heads) === JSON.stringify(['Item', 'Available', 'Location', 'Key Specs', 'Last Updated', 'Actions', 'Item ID']), 'find: columns Item|Available|Location|Key Specs|Last Updated|Actions|Item ID (got ' + heads.join('|') + ')');
  ok(!heads.includes('Identifier'), 'find: duplicate Identifier column removed');
  const tb = await p.evaluate(() => { const g = document.querySelector('.p4-toolbar'); const k = [...g.querySelectorAll('input[type=text],select,button,.selectize-input')].filter(e => e.offsetParent).map(e => Math.round(e.getBoundingClientRect().top)); return { min: Math.min(...k), max: Math.max(...k) }; });
  ok(tb.max - tb.min <= 12, 'find: toolbar is a single row (tops ' + tb.min + '..' + tb.max + ')');
  ok(await p.locator('.p4-view').count() > 0, 'find: tank items carry a View button'); ok(await p.locator('.p4-reorder').count() > 0, 'find: Re-order buttons');

  // ---- Tank 1 ----------------------------------------------------------------------------------------------------
  await go('go_ln2_1'); await p.waitForSelector('.ln2-rk', { timeout: 30000 }); t = await txt(); await shot('tank1');
  ok(!/How to find and log a vial/.test(t) && !/Occupancy/i.test(t), 'tank: how-to block and OCCUPANCY list gone from the page');
  const h = await p.evaluate(() => Math.round(document.querySelector('.ln2-p4-nav').getBoundingClientRect().height)); ok(h <= 130, 'tank: header height ' + h + 'px <= 130 (box row may wrap to a second line)');
  const bx = await p.evaluate(() => { const w = document.querySelector('.ln2-bxwrap'); if (!w) return null; const r = w.getBoundingClientRect(); return [...w.children].every(c => c.getBoundingClientRect().right <= window.innerWidth) ; });
  ok(bx === true, 'tank: box buttons stay inside the screen (wrap)');
  const racks = await p.$$eval('.ln2-rk', e => e.map(x => x.innerText.trim())); ok(racks.length === 7 && /^A · \d+%$/.test(racks[0]), 'tank 1: rack pills A..G with % (' + racks.join(',') + ')');
  const rows = await p.evaluate(() => { const g = document.querySelector('.ln2-slotgrid'); return g ? Math.round(g.getBoundingClientRect().bottom) : -1; }); ok(rows > 0 && rows <= 768, 'tank: 9x9 grid bottom at ' + rows + 'px (<= 768)');
  await p.click('.ln2-rk:has-text("D ·")'); await p.waitForTimeout(1500); await p.locator('.ln2-bx').nth(2).click(); await p.waitForTimeout(1500);
  const sel = await p.$eval('.ln2-bx.is-on', e => e.innerText); const mem = await p.evaluate(() => Object.entries(localStorage).filter(([k]) => k.startsWith('gulab.ln2.')));
  ok(mem.length === 1 && /"rack":"D"/.test(mem[0][1]), 'tank: last rack/box saved in localStorage ' + JSON.stringify(mem));
  await go('go_dashboard'); await p.reload(); await p.waitForSelector('#go_ln2_1', { timeout: 60000 }); await p.waitForTimeout(5000); await go('go_ln2_1'); await p.waitForSelector('.ln2-bx.is-on', { timeout: 20000 });
  ok((await p.$eval('.ln2-rk.is-on', e => e.innerText)).startsWith('D'), 'tank: reopening restores rack D after a browser reload'); ok((await p.$eval('.ln2-bx.is-on', e => e.innerText)) === sel, 'tank: ...and the same box (' + sel + ')');
  await p.click('.ln2-guide-pill'); await p.waitForTimeout(1200); ok(/How to find and log a vial/.test(await p.innerText('.modal-body')), 'tank: Quick guide popup holds the how-to'); await p.click('.modal-footer button'); await p.waitForTimeout(800);

  await go('go_ln2_2'); await p.waitForSelector('.ln2-rk', { timeout: 30000 }); await shot('tank2');
  const rk2 = await p.$$eval('.ln2-rk', e => e.map(x => x.innerText.trim())); const h2 = await p.evaluate(() => Math.round(document.querySelector('.ln2-p4-nav').getBoundingClientRect().height));
  ok(rk2.length === 12 && /^1 · \d+%$/.test(rk2[0]), 'tank 2: numeric rack pills 1..12 (' + rk2.slice(0, 3).join(',') + '...)'); ok(h2 <= 130, 'tank 2: header height ' + h2 + 'px <= 130');
  // ---- live refresh: take a vial out in Tank 1; Find and the Dashboard must follow with no manual refresh --------------------------
  const dataDir = process.argv[5]; const fs = require('fs');
  const csvCount = nm => { if (!dataDir) return null; const rows = fs.readFileSync(dataDir + '/tanks/tank_slots.csv', 'utf8').split('\n').slice(1); return rows.filter(r => r.split('","')[4] === nm).length; };
  // members only see boxes registered to them on the Dashboard, so work in one of their own Tank 1 boxes (synthetic data splits box owners)
  if (!admin) { await go('go_dashboard'); await p.locator('.p4-boxrow', { hasText: 'Tank 1' }).first().click(); await p.waitForTimeout(2500); } else await go('go_ln2_1');
  await p.waitForSelector('.ln2-slot', { timeout: 20000 });
  const uniq = (() => { if (!dataDir) return null; const m = {}; for (const r of fs.readFileSync(dataDir + '/tanks/tank_slots.csv', 'utf8').split('\n').slice(1)) { const c = r.split('","'); if (c.length > 10) (m[c[4]] = m[c[4]] || new Set()).add(c[10]); } return Object.keys(m).filter(k => m[k].size === 1); })();
  const fb = await p.evaluate(u => { const s = [...document.querySelectorAll('.ln2-slot:not(.is-empty)')].find(x => !u || u.includes(x.querySelector('.ln2-slot-m').innerText)); return s ? { name: s.querySelector('.ln2-slot-m').innerText, rack: document.querySelector('.ln2-rk.is-on').innerText.split(' ')[0], box: document.querySelector('.ln2-bx.is-on').innerText.match(/\d+/)[0] } : null; }, uniq);
  const findAvail = async name => { await go('go_inventory'); await p.fill('#inventory-all_search', name); await p.waitForTimeout(2500); const rows = await p.$$eval('#inventory-all_table tbody tr', r => r.map(x => [...x.querySelectorAll('td')].map(c => c.innerText.trim()))); const hit = rows.filter(r => r[0] && r[0].split('\n')[0] === name); return hit.length === 1 ? parseInt(hit[0][1]) : null; };
  const boxN = async () => { await go('go_dashboard'); const r = await p.$$eval('.p4-boxrow', e => e.map(x => x.innerText.replace(/\s+/g, ' '))); const m = r.find(x => x.includes('Tank 1') && x.includes('Rack ' + fb.rack + ' ') && x.includes('Box ' + fb.box + ' ')); return m ? parseInt(m.match(/(\d+)\/81/)[1]) : null; };
  const nBefore = admin ? null : await boxN();
  await go('go_ln2_1'); await p.waitForSelector('.ln2-slot', { timeout: 20000 }); const exp0 = csvCount(fb.name);
  await p.locator('.ln2-slot:not(.is-empty)', { hasText: fb.name }).first().click(); await p.waitForTimeout(500);
  const takeBtn = p.locator('.ln2-actbar button:has-text("Take out")');
  if (await takeBtn.isEnabled()) {
    await takeBtn.click(); await p.waitForTimeout(3000); ok(await p.locator('.shiny-notification:has-text("Undo")').count() > 0, 'tank: Take out is zero-confirm and shows an Undo toast');
    const avail = await findAvail(fb.name); const exp1 = csvCount(fb.name);
    ok(avail !== null && exp1 !== null && avail === exp1 && exp1 === exp0 - 1, 'live: Find "Available" for ' + fb.name + ' = ' + avail + ' (tank file: ' + exp0 + ' -> ' + exp1 + '), no manual refresh');
    if (!admin) { const nAfter = await boxN(); ok(nBefore !== null && nAfter === nBefore - 1, 'live: Dashboard My LN2 Boxes ' + nBefore + ' -> ' + nAfter + ' without refresh'); } else { await go('go_dashboard'); ok(/Action Items/.test(await txt()), 'live: Dashboard renders after the change'); }
  } else console.log('SKIP live take-out: Take out button disabled for this role');

  // ---- Requisitions ---------------------------------------------------------------------------------------------------
  await go('go_requisitions'); await p.waitForSelector('#requisitions-table table', { timeout: 30000 }); await p.waitForTimeout(1500); await shot('requisitions');
  const on = await p.$eval('.req-chip.is-on', e => e.innerText.trim()); ok(admin ? /^Active/.test(on) : /^My requests/.test(on), 'requisitions: default view chip = ' + on);
  const fit = await p.evaluate(() => { const s = document.querySelector('#requisitions-table .dataTables_scrollBody'); return s ? [s.scrollWidth, s.clientWidth] : null; }); ok(fit && fit[0] <= fit[1] + 1, 'requisitions: no horizontal cut at 1366px (' + (fit || []).join('/') + ')');
  const th = await p.$$eval('#requisitions-table .dataTables_scrollHead thead th', e => e.filter(x => x.offsetParent).map(x => x.innerText.trim())); for (const c of ['Project', 'Total Price', 'Status', 'Priority', 'ERP Requisition', 'PO Number', 'Quantity', 'Requester']) ok(th.includes(c), 'requisitions: column ' + c + ' visible');
  ok(await p.locator('#requisitions-add').isVisible() && await p.locator('#requisitions-copy_request').isVisible(), 'requisitions: + New request and Order again');
  ok(admin === await p.locator('#requisitions-capture_open').isVisible(), 'requisitions: Sync with ERP is admin-only'); ok(await p.locator('.req-more-dd button').isVisible(), 'requisitions: More menu');
  ok((await p.locator('.req-budgets .req-budget').count() > 0) === admin, 'requisitions: budget strip admin-only');
  const hh = await p.evaluate(() => Math.round(document.querySelector('.req-p4-bar2').getBoundingClientRect().bottom - document.querySelector('.req-p4-bar1').getBoundingClientRect().top)); ok(hh <= 120, 'requisitions: two-layer header height ' + hh + 'px');

  const real = errs.filter(e => !/favicon|Failed to load resource/.test(e)); ok(real.length === 0, 'console: no errors ' + JSON.stringify(real));
  if (errs.length !== real.length) console.log('NOTE ignored resource errors: ' + JSON.stringify(errs.filter(e => /Failed to load resource/.test(e))));
  await b.close(); process.exit(fails ? 1 : 0);
})().catch(e => { console.log('FAIL exception ' + e.message); process.exit(1); });
