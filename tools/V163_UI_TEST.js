// v1.6.3 browser checks (Playwright): bulk Rack / Box owner assignment on LN2 Tank 1 (and Freezer layouts if one is configured).
// Usage: NODE_PATH=$(npm root -g) node tools/V163_UI_TEST.js <url> <data_dir> [screenshot_dir]   (app on SYNTHETIC data, signed in as an admin)
const { chromium } = require('playwright'); const fs = require('fs');
const [,, url, dd, shots] = process.argv; let fails = 0; const ok = (c, m) => { console.log((c ? 'PASS ' : 'FAIL ') + m); if (!c) fails++; };
const boxes = () => fs.existsSync(dd + '/tanks/tank_boxes.csv') ? fs.readFileSync(dd + '/tanks/tank_boxes.csv', 'utf8').trim().split('\n').slice(1).map(l => l.replace(/"/g, '').split(',')) : [];
(async () => {
  const b = await chromium.launch(); const p = await (await b.newContext({ viewport: { width: 1366, height: 768 } })).newPage();
  const errs = []; p.on('pageerror', e => errs.push(e.message)); const shot = async n => { if (shots) await p.screenshot({ path: `${shots}/v163_${n}.png` }); };
  await p.goto(url); await p.waitForSelector('#go_dashboard', { timeout: 60000 }); await p.waitForTimeout(4000);
  await p.click('#go_ln2_1'); await p.waitForSelector('.ln2-rk', { timeout: 30000 }); await p.waitForTimeout(1500);
  const pre = await p.evaluate(() => { const r1 = [...document.querySelectorAll('.ln2-nv-r1r, .ln2-nv-r2c, .ln2-nv-r2r')].filter(e => e.offsetParent).map(e => Math.round(e.getBoundingClientRect().top)); const btn = [...document.querySelectorAll('.ln2-own-btn')].find(e => e.offsetParent); const st = [...document.querySelectorAll('.ln2-p4-stat')].find(e => e.offsetParent); return { r1, h: btn && btn.getBoundingClientRect().height, txt: btn && btn.innerText, before: btn && st && btn.getBoundingClientRect().right <= st.getBoundingClientRect().left + 1, rows: new Set(r1).size }; });
  ok(pre.h === 28 && /Owner: Assign/.test(pre.txt), 'ln2: Owner button 28px "' + pre.txt + '"'); ok(pre.before, 'ln2: Owner button sits left of the items / Out label'); ok(pre.rows === 2, 'ln2: two-row top bar kept ' + JSON.stringify(pre.r1)); await shot('ln2_bar');
  const pickWho = async ns => { await p.click(`#${ns}-own_to + .selectize-control .selectize-input`); await p.click(`.selectize-dropdown-content .option:has-text("Alice")`); };
  // --- bulk racks: A (preselected current rack) + C
  await p.click('.ln2-rk:has-text("A ·")'); await p.waitForTimeout(800);
  await p.click('.ln2-own-btn'); await p.waitForSelector('#ln2_1-own_racks_wrap'); await pickWho('ln2_1'); await shot('ln2_modal');
  const chk = await p.$$eval('#ln2_1-own_racks_wrap input', e => e.map(x => x.value + (x.checked ? '*' : '')).join(','));
  ok(/A\*/.test(chk) && !/B\*/.test(chk), 'modal: current rack preselected (' + chk + ')');
  await p.click('#ln2_1-own_racks_wrap label:text-is("C")'); await p.click('#ln2_1-own_ok'); await p.waitForTimeout(2000);
  let rows = boxes(); const own = (t, r) => rows.filter(x => x[0] === t && x[1] === r && x[5] === 'Alice Researcher').length;
  ok(own('LN2-TANK-1', 'A') === 13 && own('LN2-TANK-1', 'C') === 13 && own('LN2-TANK-1', 'B') === 0, 'racks A + C: all 13 boxes each saved to csv');
  ok(/Owner: Alice Researcher/.test(await p.innerText('.ln2-own-btn')), 'button now reads rack owner');
  // --- select all racks toggle
  await p.click('.ln2-own-btn'); await p.waitForSelector('#ln2_1-own_racks_all'); await p.click('#ln2_1-own_racks_all');
  ok((await p.$$eval('#ln2_1-own_racks_wrap input:checked', e => e.length)) === 7, 'Select all Racks ticks all 7'); await p.click('#ln2_1-own_racks_all'); await p.click('.modal-footer button:has-text("Cancel")'); await p.waitForTimeout(800);
  // --- multi box mode: boxes 2,4 of rack A -> Bob
  await p.click('.ln2-own-btn'); await p.waitForSelector('#ln2_1-own_mode'); await p.click('#ln2_1-own_mode input[value=boxes]'); await p.waitForTimeout(500);
  await p.click(`#ln2_1-own_to + .selectize-control .selectize-input`); await p.click(`.selectize-dropdown-content .option:has-text("Bob")`);
  await p.click('#ln2_1-own_boxes_wrap label:text-is("2")'); await p.click('#ln2_1-own_boxes_wrap label:text-is("4")'); await shot('ln2_boxes_mode'); await p.click('#ln2_1-own_ok'); await p.waitForTimeout(2000);
  rows = boxes(); const bob = rows.filter(x => x[0] === 'LN2-TANK-1' && x[1] === 'A' && /Bob/.test(x[5])).map(x => x[2]).sort().join(',');
  ok(/(^|,)4(,|$)/.test(bob) && /(^|,)2(,|$)/.test(bob), 'current box 1 + picked boxes 2, 4 of rack A saved for Bob (' + bob + ')');
  ok(/Mixed/.test(await p.innerText('.ln2-own-btn')), 'button shows Mixed for rack with different box owners');
  // --- Box Owner tag + single-box edit
  await p.click('.ln2-owner-pill:has-text("All boxes")'); await p.waitForTimeout(800); await p.click('.ln2-bx:has-text("B2")'); await p.waitForTimeout(1200); const tag = await p.innerText('.ln2-own-tag'); ok(/Box Owner: Bob/.test(tag), 'box header: ' + tag); await shot('ln2_box_tag');
  await p.click('.ln2-own-tag'); await p.waitForSelector('#ln2_1-own_boxes_wrap'); const only = await p.$$eval('#ln2_1-own_boxes_wrap input:checked', e => e.map(x => x.value).join(','));
  ok(only === '2', 'clicking the tag opens single-box mode on the current box'); await p.click('.modal-footer button:has-text("Cancel")'); await p.waitForTimeout(600);
  // --- My boxes filter: sign in is admin; give whole rack E to the admin name then check filter
  await p.click('.ln2-rk:has-text("E ·")'); await p.waitForTimeout(800); await p.click('.ln2-own-btn'); await p.waitForSelector('#ln2_1-own_racks_wrap');
  const members = await p.$$eval('#ln2_1-own_to option', e => e.map(x => x.value)); console.log('members:', members.join('|'));
  await p.click(`#ln2_1-own_to + .selectize-control .selectize-input`); await p.click(`.selectize-dropdown-content .option >> nth=1`); const who = await p.$eval('#ln2_1-own_to', e => e.value);
  await p.click('#ln2_1-own_ok'); await p.waitForTimeout(2000); await p.click('.ln2-owner-pill:has-text("All boxes")'); await p.waitForTimeout(800);
  const nAll = await p.$$eval('.ln2-bx', e => e.length); await p.click('.ln2-owner-pill:has-text("My boxes")'); await p.waitForTimeout(1000);
  const nMine = await p.$$eval('.ln2-bx', e => e.length); ok(nAll === 13 && nMine === 13, 'My boxes: rack E (owner ' + who + ') shows ' + nMine + ' of ' + nAll);
  await p.click('.ln2-rk:has-text("A ·")'); await p.waitForTimeout(1000); const nA = await p.$$eval('.ln2-bx', e => e.length); ok(nA === 0, 'My boxes: rack A (owned by Alice / Bob) hidden, shows ' + nA);
  await p.click('.ln2-owner-pill:has-text("All boxes")'); await p.waitForTimeout(800); ok((await p.$$eval('.ln2-bx', e => e.length)) === 13, 'All boxes brings rack A back'); await shot('ln2_myboxes');
  // --- Freezer layouts: configure one (3 racks x 4 boxes), bulk racks + multi boxes, Box Owner tag, My boxes
  await p.click('#go_equipment_directory'); await p.waitForTimeout(2500); await p.click('a[data-value="layout"], .nav-link:has-text("Freezer layouts")'); await p.waitForTimeout(2000);
  if (!(await p.locator('.freezer-layout .ln2-own-btn:visible').count())) {
    await p.click('.freezer-wizard-btn'); await p.waitForSelector('#shiny-modal .selectize-input'); await p.evaluate(() => { const e = document.querySelector('select[id$="wz_equip"]').selectize; e.setValue(Object.keys(e.options).filter(k => k)[0]); });
    await p.fill('input[id$="wz_racks"]', '3'); await p.fill('input[id$="wz_boxes"]', '4'); await p.click('button[id$="wz_ok"]'); await p.waitForTimeout(3500);
  }
  const fb = '.freezer-layout .ln2-own-btn'; ok(await p.locator(fb).count() === 1, 'freezer: Owner button present'); await shot('freezer_bar');
  const fns = await p.evaluate(() => document.querySelector('.freezer-layout .ln2-own-btn').getAttribute('onclick').match(/'([^']+)-own_open'/)[1]);
  await p.click(fb); await p.waitForSelector(`#${fns}-own_racks_wrap`); await p.click(`#${fns}-own_to + .selectize-control .selectize-input`); await p.click('.selectize-dropdown-content .option:has-text("Alice")');
  await p.click(`#${fns}-own_racks_wrap label:text-is("2")`); await p.click(`#${fns}-own_ok`); await p.waitForTimeout(2000);
  rows = boxes(); const fid = rows.filter(x => !/LN2-TANK/.test(x[0])); const f1 = fid.filter(x => x[1] === '1' && /Alice/.test(x[5])).length, f2 = fid.filter(x => x[1] === '2' && /Alice/.test(x[5])).length;
  ok(f1 === 4 && f2 === 4, 'freezer: racks 1 + 2 (current + ticked) -> all 4 boxes each saved (' + f1 + ',' + f2 + ')');
  await p.click(fb); await p.waitForSelector(`#${fns}-own_mode`); await p.click(`#${fns}-own_mode input[value=boxes]`); await p.click(`#${fns}-own_to + .selectize-control .selectize-input`); await p.click('.selectize-dropdown-content .option:has-text("Bob")');
  await p.click(`#${fns}-own_boxes_wrap label:text-is("3")`); await p.click(`#${fns}-own_ok`); await p.waitForTimeout(2000);
  rows = boxes(); ok(rows.filter(x => !/LN2-TANK/.test(x[0]) && x[1] === '1' && /Bob/.test(x[5])).map(x => x[2]).sort().join(',') === '1,3', 'freezer: boxes 1 (current) + 3 of rack 1 -> Bob');
  await p.click('.freezer-layout .ln2-owner-pill:has-text("All boxes")'); await p.waitForTimeout(800);
  ok(/Box Owner: Bob/.test(await p.innerText('.freezer-layout .ln2-own-tag')), 'freezer: Box Owner tag'); await shot('freezer_tag');
  await p.click('.freezer-layout .ln2-owner-pill:has-text("My boxes")'); await p.waitForTimeout(800);
  const fchips = await p.$$eval('.freezer-layout .ln2-lvl', e => e.length); ok(fchips === 0 || fchips === 1, 'freezer: My boxes hides boxes owned by others (' + fchips + ' of 4 chips)');
  await p.click('.freezer-layout .ln2-owner-pill:has-text("All boxes")'); await p.waitForTimeout(800); ok((await p.$$eval('.freezer-layout .ln2-lvl', e => e.length)) === 4, 'freezer: All boxes shows 4');
  ok(errs.length === 0, 'no page errors ' + errs.join(';'));
  // --- Tank 2 uses the same controls
  await p.click('#go_ln2_2'); await p.waitForSelector('#ln2_2-p4_status .ln2-own-btn', { timeout: 30000 }); ok(true, 'tank 2 has the Owner button');
  await b.close(); console.log(fails ? fails + ' FAILED' : 'ALL PASSED'); process.exit(fails ? 1 : 0);
})();
