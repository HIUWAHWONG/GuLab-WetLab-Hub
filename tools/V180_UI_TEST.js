// v1.8.0 LN2 Box map UI test (drag select, Copy skip/overwrite, Clear confirm, Undo). Needs a sandbox server on :80 (make_test_data.R + make_test_tanks.R, GULAB_AUTH_MODE=auto) and Playwright; counts rows in /tmp/gd/tanks/tank_slots.csv.
const { chromium } = require('playwright'); const fs=require('fs');
const cnt = () => { const t=fs.readFileSync('/tmp/gd/tanks/tank_slots.csv','utf8').split('\n'); return t.filter(l=>/^"?LN2-TANK-1"?,"?A"?,"?1"?,/.test(l)).length; };
(async () => {
  const b = await chromium.launch(); const p = await b.newPage({ viewport: { width: 1500, height: 1000 } });
  const errs = []; p.on('pageerror', e => errs.push(String(e)));
  await p.goto('http://localhost:80/'); await p.waitForTimeout(15000);
  await p.getByText('Tank 1', { exact: true }).first().click(); await p.waitForTimeout(4000);
  const cell = k => p.locator(`.ln2-slotgrid .ln2-slot[data-k="${k}"]`);
  const bar = async () => (await p.locator('.ln2-floatbar').innerText().catch(()=>'none')).replace(/\n/g,' | ');
  const drag = async (a,c) => { const x=await cell(a).boundingBox(), y=await cell(c).boundingBox(); await p.mouse.move(x.x+5,x.y+5); await p.mouse.down(); await p.mouse.move(y.x+5,y.y+5,{steps:6}); await p.mouse.up(); await p.waitForTimeout(900); };
  const btn = (t) => p.locator('.ln2-floatbar button, .ln2-tb button').filter({ hasText: t }).first();
  console.log('start rows', cnt());
  await cell(2).click(); await p.waitForTimeout(700); console.log('1 filled:', await bar());
  await btn('Copy to').click(); await p.waitForTimeout(700); console.log('copy mode:', await bar());
  await drag(3,5); console.log('targets 3-5:', await bar());
  await btn('Paste into').click(); await p.waitForTimeout(2500); console.log('after paste rows', cnt(), '| toast:', await p.locator('.shiny-notification').allInnerTexts());
  await p.screenshot({path:'/tmp/s3.png'});
  await p.locator('.ln2-tb button').filter({hasText:'Undo'}).click(); await p.waitForTimeout(2500); console.log('after undo rows', cnt());
  // overwrite copy
  await cell(2).click(); await p.locator('.ln2-tb button').filter({hasText:'Copy'}).click(); await p.waitForTimeout(600);
  await drag(3,4); await p.locator('.ln2-over input').check(); await p.waitForTimeout(700); console.log('overwrite bar:', await bar());
  await btn('Paste into').click(); await p.waitForTimeout(2500); console.log('rows', cnt(), await p.locator('.shiny-notification').allInnerTexts());
  await p.locator('.ln2-tb button').filter({hasText:'Undo'}).click(); await p.waitForTimeout(2500); console.log('undo overwrite rows', cnt());
  // clear 2
  await drag(1,2); console.log('sel 1-2:', await bar());
  await btn('Clear').click(); await p.waitForTimeout(900); console.log('modal:', (await p.locator('.modal-body').innerText()).replace(/\n/g,' '));
  await p.locator('#'+await p.locator('button:has-text("Clear 2 vials")').getAttribute('id')).click(); await p.waitForTimeout(2500); console.log('after clear rows', cnt());
  await p.locator('.ln2-tb button').filter({hasText:'Undo'}).click(); await p.waitForTimeout(2500); console.log('undo clear rows', cnt());
  // single take out then undo
  await cell(3).click(); await btn('Take out').click(); await p.waitForTimeout(2500); console.log('take1 rows', cnt());
  await p.locator('.ln2-tb button').filter({hasText:'Undo'}).click(); await p.waitForTimeout(2500); console.log('undo take rows', cnt());
  // fill mixed: select 3..5 (3 filled) -> Fill 2 empty modal
  await drag(3,5); await btn('Fill').click(); await p.waitForTimeout(1200); console.log('fill modal:', (await p.locator('.ln2-warnbox').innerText().catch(()=>'no warn')).replace(/\n/g,' '));
  await p.keyboard.press('Escape'); await p.waitForTimeout(500);
  console.log(errs);
  await b.close();
})();
