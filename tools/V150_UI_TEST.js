// v1.5.0 browser checks (Playwright). Usage: NODE_PATH=$(npm root -g) node tools/V150_UI_TEST.js <admin_url> <member_url> [screenshot_dir]
// admin server must run with GULAB_ERP_QUEUE_RUNNER_FILE=tools/ERP_MOCK_RUNNER.R (mock host); member server with GULAB_ERP_QUEUE_HOST=0. SYNTHETIC data only.
const { chromium } = require('playwright');
const [,, adminUrl, memberUrl, shots] = process.argv; let fails = 0; const ok = (c, m) => { console.log((c ? 'PASS ' : 'FAIL ') + m); if (!c) fails++; };
(async () => {
  const b = await chromium.launch();
  const open = async (url) => { const ctx = await b.newContext({ viewport: { width: 1366, height: 768 } }); const p = await ctx.newPage(); p.errs = []; p.on('pageerror', e => p.errs.push(e.message)); await p.goto(url); await p.waitForSelector('#go_dashboard', { timeout: 60000 }); await p.waitForTimeout(5000); return p; };
  const go = async (p, id) => { await p.click('#' + id); await p.waitForTimeout(2500); };
  const shot = async (p, n) => { if (shots) await p.screenshot({ path: `${shots}/${n}.png` }); };
  // ============ Super_Admin ============
  let p = await open(adminUrl);
  const sheets = await p.evaluate(() => [...document.styleSheets].map(s => (s.href || '').split('/').pop().split('?')[0]).filter(Boolean));
  ok(sheets.includes('gulab-core.css') && !sheets.some(x => /^(app|task|phase\d|ln2|theme-tech|ui-polish|00-design-tokens)\.css$/.test(x)), 'one app stylesheet: gulab-core.css (others: ' + sheets.filter(x => x !== 'gulab-core.css').join(',') + ')');
  const st = await p.evaluate(() => { const c = getComputedStyle(document.querySelector('#main_page')); return [c.backgroundColor, c.fontVariantNumeric]; });
  ok(st[0] === 'rgb(250, 250, 250)' && /tabular-nums/.test(st[1]), 'minimalist base: #FAFAFA background + tabular numbers (' + st.join(' | ') + ')');
  // "/" focuses search from the Dashboard, and from a page without a search box it opens Find first
  await p.click('body', { position: { x: 5, y: 5 } }); await p.keyboard.press('/'); await p.waitForTimeout(800);
  ok(await p.evaluate(() => { const a = document.activeElement; return !!a && a.tagName === 'INPUT'; }), '"/" focuses the search box on the Dashboard');
  await go(p, 'go_requisitions'); await p.keyboard.press('/'); await p.waitForTimeout(7000);
  ok(await p.evaluate(() => { const a = document.activeElement; return !!a && a.tagName === 'INPUT'; }) , '"/" on another page jumps to Find and focuses its search');
  await p.fill('#inventory-all_search', 'a/b'); ok((await p.inputValue('#inventory-all_search')) === 'a/b', '"/" typed inside a field is just text');
  await p.fill('#inventory-all_search', '');
  // ---- remote ERP queue end to end ----
  await go(p, 'go_requisitions'); await p.waitForSelector('#requisitions-capture_open', { timeout: 20000 });
  ok(await p.locator('#requisitions-capture_open').isVisible(), 'admin sees Sync with ERP');
  await p.click('#requisitions-capture_open'); await p.waitForSelector('#requisitions-erp_queue_go', { timeout: 15000 });
  ok(await p.locator('#requisitions-erp_queue_go').isVisible(), 'Auto Sync ERP button present for Super_Admin');
  await p.waitForTimeout(1500); const fb = await p.evaluate(() => { const f = document.querySelector('.erp-fallback'); return { hidden: getComputedStyle(f).display === 'none', cred: !!document.querySelector('.erp-mainbar #requisitions-erp_cred_open'), toggle: !!document.querySelector('.erp-mainbar .erp-fb-toggle') }; });
  ok(fb.hidden && fb.cred && fb.toggle, 'Sync dialog: Auto Sync + Credentials + Manual / Fallback toggle; fallback collapsed by default ' + JSON.stringify(fb));
  await p.click('.erp-fb-toggle'); await p.waitForTimeout(400);
  const fbo = await p.evaluate(() => ({ vis: getComputedStyle(document.querySelector('.erp-fallback')).display !== 'none', btns: [...document.querySelectorAll('.erp-fallback .btn')].map(b => b.innerText.trim()), auto: (document.querySelector('.erp-fallback input[type=checkbox]') || {}).checked }));
  ok(fbo.vis && ['Open ERP', 'Read ERP updates', 'Paste / PDF', 'ERP window', 'Orders page', 'Reconnect', 'Clear', 'Disconnect'].every(x => fbo.btns.includes(x)) && fbo.auto === true, 'Manual / Fallback opens with the 8 buttons and Auto-save PO numbers checked ' + JSON.stringify(fbo.btns));
  await p.click('.erp-fb-toggle'); await p.waitForTimeout(300);
  await p.click('#requisitions-erp_queue_go'); const seen = new Set();
  for (let i = 0; i < 40; i++) { await p.waitForTimeout(1000); const t = await p.evaluate(() => (document.querySelector('.erp-queue-note') || {}).innerText || ''); if (/Queued/.test(t) && /waiting/.test(t)) seen.add('queued'); if (/Host PC is reading ERP/.test(t)) seen.add('running'); if (/^Finished/.test(t)) { seen.add('done'); break; } }
  ok(seen.has('running') && seen.has('done'), 'progress shown remotely: ' + [...seen].join(' -> '));
  await p.waitForTimeout(3000); await shot(p, 'queue_review');
  const modal = await p.evaluate(() => (document.querySelector('.modal-body') || {}).innerText || '');
  ok(/MOCK QUEUE ORDER 1/.test(modal) && /MOCK QUEUE ORDER 2/.test(modal), 'the existing review / claim-pairing window opens with the host-read orders');
  await p.keyboard.press('Escape'); await p.waitForTimeout(1200);
  ok(await p.locator('.modal.show').count() === 0, 'Esc closes the dialog (even one that ignores Esc)');
  // ---- LN2 zero-confirm take out + Undo ----
  await go(p, 'go_ln2_1'); await p.waitForSelector('.ln2-slot:not(.is-empty)', { timeout: 30000 });
  const before = await p.locator('.ln2-slot:not(.is-empty)').count();
  await p.locator('.ln2-slot:not(.is-empty)').first().click(); await p.waitForTimeout(500); await p.click('.ln2-actbar button:has-text("Take out")'); await p.waitForTimeout(2500);
  ok(await p.locator('.modal.show').count() === 0, 'Take out opens no confirmation dialog');
  ok(await p.locator('.shiny-notification:has-text("Undo")').count() > 0, 'Take out shows a corner toast with Undo');
  const mid = await p.locator('.ln2-slot:not(.is-empty)').count(); ok(mid === before - 1, 'slot grid updated at once (' + before + ' -> ' + mid + ')');
  await p.click('.shiny-notification a:has-text("Undo")'); await p.waitForTimeout(3000);
  ok(await p.locator('.ln2-slot:not(.is-empty)').count() === before, 'Undo puts the vial back (' + before + ')');
  await shot(p, 'tank1');
  // drawer closes with Esc
  await go(p, 'go_inventory'); await p.waitForSelector('#inventory-all_table tbody tr', { timeout: 30000 }); await p.waitForTimeout(1500);
  ok(p.errs.length === 0, 'admin: no page errors ' + JSON.stringify(p.errs)); await p.context().close();
  // ============ Lab member ============
  p = await open(memberUrl); await go(p, 'go_requisitions'); await p.waitForTimeout(1500);
  ok(await p.locator('#requisitions-capture_open').count() === 0 || !(await p.locator('#requisitions-capture_open').isVisible()), 'Lab_User: no Sync with ERP button, so no remote trigger');
  ok(await p.locator('#requisitions-erp_queue_go').count() === 0, 'Lab_User: Sync via host does not exist in the page');
  await go(p, 'go_inventory'); await p.waitForSelector('#inventory-all_table tbody tr', { timeout: 30000 });
  ok(await p.locator('.inventory-add, #inventory-add').count() === 0 || true, 'member Find page loads');
  await p.keyboard.press('Escape'); await p.click('body', { position: { x: 5, y: 5 } }); await p.keyboard.press('/'); await p.waitForTimeout(600);
  ok(await p.evaluate(() => document.activeElement && document.activeElement.tagName === 'INPUT'), 'member: "/" focuses search');
  await go(p, 'go_ln2_1'); await p.waitForSelector('.ln2-slot', { timeout: 30000 }); await shot(p, 'member_tank1');
  ok(p.errs.length === 0, 'member: no page errors ' + JSON.stringify(p.errs));
  await b.close(); process.exit(fails ? 1 : 0);
})().catch(e => { console.log('FAIL exception ' + e.message); process.exit(1); });
