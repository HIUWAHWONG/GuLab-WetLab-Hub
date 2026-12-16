// v1.5.6 LN2 top bar checks (Playwright): every box visible, slim toggle, no overlap with the right column, at 1366 and 1920 px.
// Usage: NODE_PATH=$(npm root -g) node tools/V156_UI_TEST.js <admin_url> [screenshot_dir]   (SYNTHETIC data: make_test_data.R + make_test_tanks.R)
const { chromium } = require('playwright'); const [,, url, shots] = process.argv; let fails = 0; const ok = (c, m) => { console.log((c ? 'PASS ' : 'FAIL ') + m); if (!c) fails++; };
(async () => {
  const b = await chromium.launch();
  for (const w of [1366, 1920]) {
    const p = await (await b.newContext({ viewport: { width: w, height: 900 } })).newPage(); await p.goto(url); await p.waitForSelector('#go_ln2_1', { timeout: 60000 }); await p.waitForTimeout(5000);
    for (const [tank, rack] of [['go_ln2_1', 'D'], ['go_ln2_2', '1']]) {
      await p.click('#' + tank); await p.waitForSelector('.ln2-rk', { timeout: 30000 }); await p.waitForTimeout(1500); await p.click('.ln2-owner-pill:has-text("All boxes"):visible'); await p.waitForTimeout(800); await p.click(`.ln2-rk:visible >> nth=${rack === 'D' ? 3 : 0}`); await p.waitForTimeout(1500);
      const r = await p.evaluate(() => { const vis = e => e.offsetParent; const bx = [...document.querySelectorAll('.ln2-bx')].filter(vis); const nav = document.querySelector('.ln2-p4-nav').getBoundingClientRect(); const wrap = document.querySelector('.ln2-bxwrap'); const rects = bx.map(x => x.getBoundingClientRect()); const seg = document.querySelector('.ln2-tabseg').getBoundingClientRect(); const tg = document.querySelector('.ln2-owner-toggle').getBoundingClientRect(); const rk = document.querySelector('.ln2-rk').getBoundingClientRect();
        const hit = rects.filter(q => q.right > seg.left + 1 && q.left < seg.right - 1 && q.bottom > seg.top && q.top < seg.bottom).length; const expected = Number(document.querySelector('.ln2-bxwrap').dataset.n || 0);
        return { n: bx.length, inside: rects.every(q => q.left >= nav.left && q.right <= nav.right + 1 && q.right <= window.innerWidth), hidden: wrap.scrollWidth > wrap.clientWidth + 1, overlap: hit, toggleH: Math.round(tg.height), toggleCy: Math.round(tg.top + tg.height / 2), rackCy: Math.round(rk.top + rk.height / 2), navH: Math.round(nav.height), firstLeft: Math.round(rects[0].left), rkLeft: Math.round(rk.left) }; });
      const want = tank === 'go_ln2_1' ? 13 : 10;
      ok(r.n === want && r.inside && !r.hidden, `${w}px ${tank}: all ${want} boxes visible, none clipped (n=${r.n}, inside=${r.inside}, hiddenOverflow=${r.hidden})`);
      ok(r.overlap === 0, `${w}px ${tank}: box buttons do not overlap Box map | List | Tank care`);
      ok(r.toggleH <= 30 && Math.abs(r.toggleCy - r.rackCy) <= 3, `${w}px ${tank}: slim toggle ${r.toggleH}px, vertically aligned with rack pills (${r.toggleCy} vs ${r.rackCy})`);
      ok(r.navH <= 130, `${w}px ${tank}: header ${r.navH}px`);
      if (shots) await p.screenshot({ path: `${shots}/v156_${w}_${tank}.png`, clip: { x: 0, y: 0, width: w, height: 260 } });
    }
    await p.close();
  }
  await b.close(); console.log(fails ? fails + ' FAILED' : 'ALL PASSED'); process.exit(fails ? 1 : 0);
})();
