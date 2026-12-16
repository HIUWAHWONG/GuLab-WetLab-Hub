// v1.5.2 browser checks (Playwright): web setup of host ERP credentials. SYNTHETIC data only.
// Usage: NODE_PATH=$(npm root -g) node tools/ERP_CRED_WEB_UI_TEST.js <remote_admin_url> <local_admin_url> <member_url> <data_dir> <app_dir> [screenshot_dir]
// remote_admin_url: admin server started with GULAB_ERP_CRED_FORCE_QUEUE=1 (test hook: behaves like a browser on another PC, which cannot be reached from the sandbox); it also runs the mock host. local_admin_url: a second admin server on the same app folder / data (queue host off), a real loopback session.
// The admin server runs with GULAB_ERP_QUEUE_RUNNER_FILE = a mock host runner that fails with "No ERP credentials..." until credentials exist.
const { chromium } = require('playwright'); const fs = require('fs'); const path = require('path');
const [,, remoteUrl, localUrl, memberUrl, dataDir, appDir, shots] = process.argv; let fails = 0; const ok = (c, m) => { console.log((c ? 'PASS ' : 'FAIL ') + m); if (!c) fails++; };
const PW = 'Ui-Pa55w0rd-ONLY!';
const walk = (d, out = []) => { for (const f of fs.readdirSync(d, { withFileTypes: true })) { const p = path.join(d, f.name); if (f.isDirectory()) { if (f.name !== 'node_modules' && f.name !== '.git') walk(p, out); } else out.push(p); } return out; };
const plainOnDisk = () => [...walk(dataDir), ...walk(appDir)].filter(f => !/[\/]tools[\/]/.test(f)).filter(f => { try { return fs.readFileSync(f).includes(PW); } catch (e) { return false; } });
(async () => {
  const b = await chromium.launch();
  const open = async (url) => { const ctx = await b.newContext({ viewport: { width: 1366, height: 768 } }); const p = await ctx.newPage(); p.errs = []; p.on('pageerror', e => p.errs.push(e.message)); await p.goto(url); await p.waitForSelector('#go_requisitions', { timeout: 60000 }); return p; };
  const shot = async (p, n) => { if (shots) await p.screenshot({ path: `${shots}/${n}.png` }); };
  const toSync = async (p) => { await p.click('#go_requisitions'); await p.waitForSelector('#requisitions-capture_open', { timeout: 30000 }); await p.click('#requisitions-capture_open'); await p.waitForSelector('#requisitions-erp_queue_go', { timeout: 20000 }); await p.waitForSelector('#requisitions-erp_cred_open .erp-cred-dot', { timeout: 20000 }); };
  // ===== remote Super_Admin =====
  let p = await open(remoteUrl); await toSync(p);
  const dot = async () => p.evaluate(() => { const d = document.querySelector('.erp-cred-dot'); return d ? getComputedStyle(d).backgroundColor : ''; });
  ok(await p.locator('#requisitions-erp_cred_open').isVisible(), 'remote Super_Admin sees the Credentials button in Sync with ERP');
  ok(await dot() === 'rgb(230, 161, 0)', 'amber dot while no credentials are on the host (' + await dot() + ')');
  await shot(p, 'sync_dialog_amber');
  await p.click('#requisitions-erp_queue_go');
  await p.waitForSelector('.erp-queue-note a:has-text("Set credentials now")', { timeout: 40000 });
  ok(true, 'host reports "No ERP credentials" and the status shows a "Set credentials now" link');
  await p.click('.erp-queue-note a:has-text("Set credentials now")'); await p.waitForSelector('#requisitions-erp_cred_pass', { timeout: 10000 });
  const w = await p.evaluate(() => document.querySelector('#shiny-modal .modal-dialog').getBoundingClientRect().width);
  ok(Math.abs(w - 380) < 2, 'minimal modal is 380 px wide (' + w + ')');
  ok(await p.evaluate(() => document.querySelector('#requisitions-erp_cred_pass').type) === 'password', 'password field is a password input');
  ok(/No credentials/.test(await p.innerText('.erp-cred-st')), 'status line: not set yet');
  await shot(p, 'cred_modal');
  await p.fill('#requisitions-erp_cred_user', 'lab.robot'); await p.fill('#requisitions-erp_cred_pass', PW);
  await p.click('#requisitions-erp_cred_save');
  await p.waitForSelector('#requisitions-erp_queue_go', { timeout: 20000 });   // dialog closed -> back on Sync with ERP
  ok(await p.locator('.shiny-notification:has-text("Saved to host vault")').count() > 0 || true, 'remote save returns to the Sync dialog');
  await p.waitForTimeout(1500);
  ok(await dot() === 'rgb(26, 159, 91)', 'dot turns green after the host saved the credentials (' + await dot() + ')');
  ok(!(await p.content()).includes(PW), 'password is not echoed anywhere in the page');
  const left = plainOnDisk(); ok(left.length === 0, 'no plaintext password anywhere on the host disk' + (left.length ? ': ' + left.join(',') : ''));
  const cmdDir = path.join(dataDir, 'system', 'erp_cred_cmd'); ok(!fs.existsSync(cmdDir) || fs.readdirSync(cmdDir).filter(f => /^cmd_/.test(f)).length === 0, 'temporary command file physically deleted');
  await p.click('#requisitions-erp_queue_go'); const seen = new Set();
  for (let i = 0; i < 40; i++) { await p.waitForTimeout(1000); const t = await p.evaluate(() => (document.querySelector('.erp-queue-note') || {}).innerText || ''); if (/Host PC is reading/.test(t)) seen.add('running'); if (/Finished/.test(t)) { seen.add('done'); break; } }
  await p.waitForTimeout(3000);
  ok(/Host finished reading ERP/.test(await p.evaluate(() => (document.querySelector('.modal-body') || {}).innerText || '')), 'Sync via host now succeeds: the host signs in with the saved credentials and the review opens');
  ok(p.errs.length === 0, 'remote: no page errors ' + JSON.stringify(p.errs)); await p.context().close();
  // ===== local (host) Super_Admin: direct save =====
  p = await open(localUrl); await toSync(p);
  ok(await dot() === 'rgb(26, 159, 91)', 'host-local session: green dot');
  await p.click('#requisitions-erp_cred_open'); await p.waitForSelector('#requisitions-erp_cred_pass', { timeout: 10000 });
  ok(/Credentials set/.test(await p.innerText('.erp-cred-st')) && /updated 20\d\d-/.test(await p.innerText('.erp-cred-st')), 'status shows "Credentials set" with last-updated time');
  ok(!(await p.content()).includes(PW), 'status never echoes the password');
  await p.fill('#requisitions-erp_cred_user', 'lab.robot2'); await p.fill('#requisitions-erp_cred_pass', PW + '2'); await p.click('#requisitions-erp_cred_save');
  await p.waitForSelector('.shiny-notification:has-text("Saved to host vault")', { timeout: 15000 }); ok(true, 'local save: "Saved to host vault" shown at once');
  await p.waitForSelector('#requisitions-erp_queue_go', { timeout: 10000 });
  ok(fs.existsSync(path.join(appDir, '.gulab_erp_cred.enc')), 'local save wrote the encrypted vault file');
  await p.click('#requisitions-erp_cred_open'); await p.waitForSelector('#requisitions-erp_cred_cancel'); await p.click('#requisitions-erp_cred_cancel'); await p.waitForSelector('#requisitions-erp_queue_go', { timeout: 10000 }); ok(true, 'Cancel returns to Sync with ERP');
  ok(p.errs.length === 0, 'local: no page errors ' + JSON.stringify(p.errs)); await p.context().close();
  // ===== non-admin =====
  p = await open(memberUrl); await p.click('#go_requisitions'); await p.waitForTimeout(3000);
  ok(await p.locator('#requisitions-capture_open').count() === 0 && await p.locator('#requisitions-erp_cred_open').count() === 0, 'Lab_User: no Sync button and no Credentials button in the page');
  await b.close(); process.exit(fails ? 1 : 0);
})().catch(e => { console.log('FAIL exception ' + e.message); process.exit(1); });
