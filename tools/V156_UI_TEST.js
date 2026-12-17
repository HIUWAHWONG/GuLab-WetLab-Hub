// v1.5.7 LN2 top bar checks (Playwright): Tank 1 (rack C, 13 boxes) and Tank 2 (rack 8; the sandbox config has 12 boxes per rack) at 1366 and 1920 px.
// One row of racks + one row of boxes on a shared left edge, no wrapping, no overlap with the right tools, stacked 68 px My/All buttons.
// Usage: NODE_PATH=$(npm root -g) node tools/V156_UI_TEST.js <admin_url> [screenshot_dir]   (SYNTHETIC data: make_test_data.R + make_test_tanks.R)
const { chromium } = require('playwright'); const [,, url, shots] = process.argv; let fails = 0; const ok = (c, m) => { console.log((c ? 'PASS ' : 'FAIL ') + m); if (!c) fails++; };
(async () => {
  const b = await chromium.launch();
  for (const w of [1366, 1920]) {
    const p = await (await b.newContext({ viewport: { width: w, height: 900 } })).newPage(); await p.goto(url); await p.waitForSelector('#go_ln2_1', { timeout: 60000 }); await p.waitForTimeout(5000);
    for (const [nav, rack, want] of [['go_ln2_1', 'C', 13], ['go_ln2_2', '8', 12]]) {
      await p.click('#' + nav); await p.waitForSelector('.ln2-rk:visible', { timeout: 30000 }); await p.waitForTimeout(1500);
      await p.click('.ln2-owner-pill:has-text("All boxes"):visible'); await p.waitForTimeout(800);
      await p.evaluate(k => { const e = [...document.querySelectorAll('.ln2-rk')].find(x => x.offsetParent && x.textContent.trim().split(/\s/)[0] === k); e.click(); }, rack); await p.waitForTimeout(1500);
      const r = await p.evaluate(() => {
        const R = e => { const q = e.getBoundingClientRect(); return { l: q.left, r: q.right, t: q.top, b: q.bottom, w: q.width, h: q.height }; };
        const vis = s => [...document.querySelectorAll(s)].filter(e => e.offsetParent);
        const bx = vis('.ln2-bx'), rk = vis('.ln2-rk'), pills = vis('.ln2-owner-pill'), nav = R(vis('.ln2-p4-nav')[0]);
        const bxw = vis('.ln2-bxwrap')[0], rkw = vis('.ln2-p4-racks')[0], r1r = R(vis('.ln2-nv-r1r')[0]), r2r = R(vis('.ln2-nv-r2r')[0]), radar = R(vis('.ln2-nv-radar')[0]);
        const tops = a => a.map(e => Math.round(e.getBoundingClientRect().top)); const spread = a => { const t = tops(a); return Math.max(...t) - Math.min(...t); };
        const right = Math.min(r1r.l, r2r.l); const bw = R(bxw), rw = R(rkw);
        return { nBox: bx.length, boxSpread: spread(bx), rackSpread: spread(rk), nRack: rk.length, pillW: pills.map(e => Math.round(e.getBoundingClientRect().width)), pillH: pills.map(e => Math.round(e.getBoundingClientRect().height)), pillTops: tops(pills), pillGap: Math.round(pills[1].getBoundingClientRect().top - pills[0].getBoundingClientRect().bottom),
          leftRack: Math.round(rk[0].getBoundingClientRect().left), leftBox: Math.round(bx[0].getBoundingClientRect().left), boxRight: Math.round(bw.r), rackRight: Math.round(rw.r), toolsLeft: Math.round(right), gap: Math.round(right - Math.max(bw.r, rw.r)), navH: Math.round(nav.h), ownLeft: Math.round(pills[0].getBoundingClientRect().left), radarRight: Math.round(radar.r), scrollBox: bxw.scrollWidth > bxw.clientWidth + 1, scrollRack: rkw.scrollWidth > rkw.clientWidth + 1,
          lastBoxVisible: (() => { const q = bx[bx.length - 1].getBoundingClientRect(); return q.right <= bw.r + 1; })(), toolsOverlapBox: bx.some(e => { const q = e.getBoundingClientRect(); const lim = Math.min(q.right, bw.r); return lim > right - 1 && q.left < r2r.r; }), bar: bx.every(e => !!e.querySelector('.ln2-bx-b span')) , label: bx[0].innerText.replace(/\s+/g, ' ') };
      });
      const tag = `${w}px ${nav}`;
      ok(r.nBox === want && r.boxSpread <= 1, `${tag} (rack ${rack}): ${want} boxes on ONE row (got ${r.nBox}, tops spread ${r.boxSpread}px)`);
      ok(r.rackSpread <= 1, `${tag}: racks on ONE row (${r.nRack} pills, spread ${r.rackSpread}px)`);
      ok(r.leftRack === r.leftBox, `${tag}: first rack and first box share one left edge (${r.leftRack} / ${r.leftBox})`);
      ok(r.pillW.every(x => x === 68) && r.pillH.every(x => x === 28) && r.pillGap === 4 && r.pillTops[1] > r.pillTops[0], `${tag}: My / All stacked vertically, 68 x 28 px, 4 px gap (${r.pillW}, ${r.pillH}, gap ${r.pillGap})`);
      ok(r.ownLeft >= r.radarRight && r.leftRack > r.ownLeft + 60, `${tag}: radar | stacked buttons | racks in order`);
      ok(r.gap >= 10 && !r.toolsOverlapBox, `${tag}: >= 10 px between the box / rack area and the right tools (gap ${r.gap}px), nothing overlaps`);
      ok(r.navH <= 100, `${tag}: header height ${r.navH}px`);
      ok(r.bar && /^B\d+ \d+%$/.test(r.label), `${tag}: compact box pills with bottom progress bar ("${r.label}")`);
      ok(!r.scrollBox && !r.scrollRack && r.lastBoxVisible, `${tag}: everything fits without scrolling`);

      if (shots) await p.screenshot({ path: `${shots}/v157_${w}_${nav}.png`, clip: { x: 0, y: 0, width: w, height: 200 } });
    }
    await p.close();
  }
  await b.close(); console.log(fails ? fails + ' FAILED' : 'ALL PASSED'); process.exit(fails ? 1 : 0);
})();
