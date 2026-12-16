// v1.5.4 browser checks (Playwright). Usage: NODE_PATH=$(npm root -g) node tools/V154_UI_TEST.js <url> <admin|member> [screenshot_dir]
// Needs a running app on SYNTHETIC test data (tools/make_test_data.R + tools/make_test_tanks.R).
const { chromium } = require('playwright');
const [,, url, role, shots] = process.argv; const admin = role === 'admin';
let fails = 0; const ok = (c, m) => { console.log((c ? 'PASS ' : 'FAIL ') + m); if (!c) fails++; };
(async () => {
  const b = await chromium.launch(); const ctx = await b.newContext({ viewport: { width: 1366, height: 768 } }); const p = await ctx.newPage();
  const errs = []; p.on('console', m => { if (m.type() === 'error' && !/404/.test(m.text())) errs.push(m.text()); }); p.on('pageerror', e => errs.push('PAGEERROR ' + e.message));
  const shot = async n => { if (shots) await p.screenshot({ path: `${shots}/v154_${role}_${n}.png` }); };
  const go = async id => { await p.click('#' + id); await p.waitForTimeout(2500); };
  await p.goto(url); await p.waitForSelector('#go_dashboard', { timeout: 60000 }); await p.waitForTimeout(5000);

  // ---- Find: zero matches, header/column layout, Actions side by side ------------------------------------------------
  await go('go_inventory'); await p.waitForSelector('#inventory-all_table table', { timeout: 30000 });
  const lay = await p.evaluate(() => { const th = [...document.querySelectorAll('#inventory-all_table .dataTables_scrollHead thead th')].filter(x => x.offsetParent); const r = th.map(x => x.getBoundingClientRect()); const ov = []; for (let i = 1; i < r.length; i++) if (r[i].left < r[i - 1].right - 1) ov.push(i); const w = {}; th.forEach((x, i) => w[x.innerText.trim()] = Math.round(r[i].width)); const a = document.querySelector('#inventory-all_table .p4-actwrap'); const rows = [...document.querySelectorAll('#inventory-all_table tbody tr')].map(x => Math.round(x.getBoundingClientRect().height)); return { ov, w, inline: a ? getComputedStyle(a).display : null, maxRow: Math.max(...rows) }; });
  ok(lay.ov.length === 0, 'find: header cells do not overlap ' + JSON.stringify(lay.w)); ok(lay.w.Location >= 200, 'find: Location column wide enough (' + lay.w.Location + 'px)'); ok(lay.inline === 'inline-flex', 'find: Actions are inline-flex'); ok(lay.maxRow <= 44, 'find: compact rows (max ' + lay.maxRow + 'px)');
  const sameRow = await p.evaluate(() => { const w = document.querySelector('#inventory-all_table .p4-actwrap'); if (!w) return null; const k = [...w.querySelectorAll('button')].map(x => Math.round(x.getBoundingClientRect().top)); return k.length < 2 || Math.max(...k) - Math.min(...k) <= 2; }); ok(sameRow !== false, 'find: -1 and Re-order on one line');
  await p.fill('#inventory-all_search', 'zzqqxxnomatch'); await p.waitForTimeout(2500);
  ok(await p.locator('#inventory-all_table .p4-empty-card').count() === 1, 'find: zero matches shows the empty-state card'); ok(!(await p.locator('.shiny-output-error').count()), 'find: no output error on zero matches'); await shot('find_empty');
  await p.fill('#inventory-all_search', ''); await p.waitForTimeout(2000);
  ok((await p.locator('#inventory-all_table tbody tr').count()) > 0, 'find: rows return after clearing the search');
  // search style
  await p.mouse.move(5, 5); await p.evaluate(() => document.activeElement && document.activeElement.blur()); await p.waitForTimeout(500); const st = await p.evaluate(() => { const i = document.querySelector('#inventory-all_search'); const c = getComputedStyle(i); return { bg: c.backgroundColor, bd: c.borderTopColor, w: c.borderTopWidth, img: c.backgroundImage.slice(0, 20) }; });
  ok(st.bg === 'rgb(241, 245, 249)' && st.bd === 'rgb(203, 213, 225)' && st.img.startsWith('url('), 'search style: #F1F5F9 fill, #CBD5E1 border, magnifier ' + JSON.stringify(st));
  await p.focus('#inventory-all_search'); await p.waitForTimeout(500); const stf = await p.evaluate(() => { const c = getComputedStyle(document.querySelector('#inventory-all_search')); return { bg: c.backgroundColor, sh: c.boxShadow }; });
  ok(stf.bg === 'rgb(255, 255, 255)' && /rgba?\(30, 58, 138/.test(stf.sh), 'search style: white fill + blue ring on focus ' + JSON.stringify(stf));

  // ---- Funding Projects: no Unassigned row; badge --------------------------------------------------------------------
  if (await p.locator('#go_funding_projects').count()) {
    await go('go_funding_projects'); await p.waitForTimeout(2500);
    const rows = await p.$$eval('#funding_projects-table tbody tr td:first-child', e => e.map(x => x.innerText.trim()));
    ok(!rows.includes('Unassigned'), 'funding: no Unassigned row in Usage (' + rows.join(',') + ')'); await shot('funding');
  }

  // ---- LN2: All boxes, left alignment, box pill bar+%, cross-tank search -----------------------------------------------
  await go('go_ln2_1'); await p.waitForSelector('.ln2-rk', { timeout: 30000 }); await p.click('.ln2-rk:has-text("D ·")'); await p.waitForTimeout(1500);
  const nav = await p.evaluate(() => { const t = [...document.querySelectorAll('.ln2-owner-pill')].map(x => x.innerText.trim()); const rk = document.querySelector('.ln2-rk').getBoundingClientRect().left; const bx = document.querySelector('.ln2-bx').getBoundingClientRect().left; const b = document.querySelector('.ln2-bx'); return { t, rk, bx, bar: !!b.querySelector('.ln2-bx-b span'), pct: (b.querySelector('.ln2-bx-p') || {}).innerText }; });
  ok(nav.t.includes('All boxes') && !nav.t.includes('All Lab'), 'ln2: All Lab renamed to All boxes (' + nav.t.join('|') + ')'); ok(Math.abs(nav.rk - nav.bx) <= 1.5, 'ln2: rack pills and box pills share one left edge (' + nav.rk + ' vs ' + nav.bx + ')'); ok(nav.bar && /^\d+%$/.test(nav.pct), 'ln2: box pills show progress bar and % (' + nav.pct + ')'); await shot('tank1');
  const nm2 = '697';   // synthetic data holds this line in both tanks
  await go('go_ln2_1'); await p.waitForSelector('.ln2-rk', { timeout: 30000 });
  await p.click('.ln2-sbox input'); await p.fill('.ln2-sbox input', 'HUVEC'); await p.waitForTimeout(2200);
  const pop = await p.$$eval('.ln2-pop-row .ln2-pop-pos', e => e.map(x => x.innerText)); const head = await p.innerText('.ln2-pop-head').catch(() => '');
  ok(pop.length > 0 && pop.every(x => /^Tank \d · Rack \S+ · Box \d+ · Slot [A-I]\d$/.test(x)), 'ln2: results carry full path labels (' + pop.slice(0, 2).join(' / ') + ')'); await shot('ln2_search');
  ok(/across all tanks/.test(head), 'ln2: search covers all tanks (' + head.replace(/\s+/g, ' ') + ')');
  await p.fill('.ln2-sbox input', nm2 || 'x'); await p.waitForTimeout(2200); const r = await p.$$eval('.ln2-pop-row .ln2-pop-pos', e => e.map(x => x.innerText)); const target = r.some(x => /^Tank 2/.test(x)) ? nm2 : null;
  ok(!!target, 'ln2: a search shows Tank 2 hits while standing in Tank 1 (' + target + ')');
  if (target) {
    const row = p.locator('.ln2-pop-row', { hasText: 'Tank 2 ·' }).first(); const label = await row.locator('.ln2-pop-pos').innerText(); await row.click(); await p.waitForTimeout(4000);
    const m = label.match(/Rack (\S+) · Box (\d+) · Slot ([A-I]\d)/);
    ok(/^\d+ ·/.test(await p.locator('.ln2-rk:visible').first().innerText()) && await p.locator('.ln2-slotgrid:visible').count() === 1, 'ln2: click switched to the Tank 2 page (numeric racks visible)');
    const st2 = await p.evaluate(() => ({ rk: (document.querySelector('.ln2-rk.is-on') || {}).innerText, bx: (document.querySelector('.ln2-bx.is-on') || {}).innerText, sel: !!document.querySelector('.ln2-slotgrid .ln2-slot.is-sel'), pulse: !!document.querySelector('.ln2-slotgrid .ln2-slot.is-pulse') }));
    ok(st2.rk && st2.rk.startsWith(m[1]) && /^B(\d+)/.exec(st2.bx || '') && /^B(\d+)/.exec(st2.bx)[1] === m[2], 'ln2: target rack/box opened (' + label + ' -> ' + st2.rk + ' / ' + st2.bx + ')'); ok(st2.sel, 'ln2: target slot selected'); await shot('ln2_tank2_after_jump');
  }
  // ---- Freezer layouts wizard (admin only) -----------------------------------------------------------------------------
  await go('go_equipment_directory'); await p.click('a[data-value="layout"], .nav-link:has-text("Freezer layouts")'); await p.waitForTimeout(2500);
  const wz = await p.locator('.freezer-wizard-btn:visible').count();
  if (!admin) ok(wz === 0, 'freezer: [+ Configure Freezer Layout] hidden for a normal user');
  else {
    ok(wz === 1, 'freezer: [+ Configure Freezer Layout] visible for admin'); await shot('freezer_before');
    await p.click('.freezer-wizard-btn'); await p.waitForSelector('#shiny-modal .selectize-input', { timeout: 10000 });
    const opts = await p.evaluate(() => Object.values(document.querySelector('select[id$="wz_equip"]').selectize.options).map(o => o.label || o.text)); ok(opts.some(x => /Centrifuge/.test(x)), 'freezer: wizard lists Lab equipment (' + opts.slice(0, 3).join(' | ') + ')');
    await p.evaluate(() => { const k = document.querySelector('select[id$="wz_equip"]').selectize; const v = Object.values(k.options).find(o => /Centrifuge/.test(o.label || o.text)).value; k.setValue(v); });
    await p.fill('input[id$="wz_racks"]', '3'); await p.fill('input[id$="wz_boxes"]', '4'); await p.check('input[name$="wz_grid"][value="10x10"]'); await p.waitForTimeout(500);
    await p.click('button[id$="wz_ok"]'); await p.waitForTimeout(3500); await shot('freezer_after');
    ok(await p.locator('#shiny-modal').count() === 0, 'freezer: wizard closes after saving');
    const g = await p.evaluate(() => { const n = sel => { const e = document.querySelector('.freezer-layout select[id$="-' + sel + '"]'); return e && e.selectize ? Object.keys(e.selectize.options).length : (e ? e.options.length : 0); }; return { slots: document.querySelectorAll('.freezer-layout .ln2-slot').length, rack: n('rack'), box: n('box'), chips: document.querySelectorAll('.freezer-layout .ln2-lvl').length }; });
    ok(g.slots === 100, 'freezer: new 10x10 grid opens immediately (' + g.slots + ' slots)'); ok(g.rack === 3 && g.box === 4 && g.chips === 4, 'freezer: 3 levels x 4 boxes (' + g.rack + 'x' + g.box + ')');
  }
  ok(errs.length === 0, 'console: no errors ' + JSON.stringify(errs.slice(0, 3)));
  await b.close(); console.log(fails ? fails + ' FAILED' : 'ALL PASSED'); process.exit(fails ? 1 : 0);
})();
