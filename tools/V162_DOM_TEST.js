// Mock PV_PO_LINE_INQ_FL DOMs -> extractor JS (async, as run by Runtime.evaluate awaitPromise) -> R parser (gulab_erp_parse_po_lines).
//  Form A: single line opens on the "PO information" block (same-origin iframe, PeopleSoft row-suffixed ids).
//  Form A2: same block as plain label/value cells (no element ids), line number from "Requisition Lines".
//  Form B: multi-row Request Line list (PO Number + Supplier Name), chevron img[src*="PT_NUI_CHEVRON"] opens the detail, Back returns; one click per distinct PO.
//  Inactive: "tab is inactive" page returns @@INACTIVE.
// Usage: node tools/V162_DOM_TEST.js   (needs playwright and Rscript; run from the app folder)
const { chromium } = require('playwright'); const { execFileSync } = require('child_process'); const fs = require('fs'), os = require('os'), path = require('path');
const src = fs.readFileSync('R/erp_suppliers.R', 'utf8');
const js = src.match(/gulab_erp_po_extract_js <- r"----\(([\s\S]*?)\)----"/)[1];
const frame = (inner) => `<html><body><div>Purchase Order Inquiry</div><iframe id="ptifrmtgtframe" srcdoc='${inner.replace(/'/g, '&#39;')}'></iframe></body></html>`;
const detailA = `<h3>PO information</h3><table>
<tr><td>PO Number</td><td><span id="PV_PO_REQV_VW2_PO_ID$0">3000342474</span></td></tr>
<tr><td>PO Date</td><td><span id="PV_PO_REQV_VW2_PO_DT$0">12/17/2026</span></td></tr>
<tr><td>PO Status</td><td><span id="PV_PO_REQV_VW2_PO_STATUS$0">Dispatched</span></td></tr>
<tr><td>Buyer</td><td><span id="PV_PO_REQV_VW2_BUYER_ID$0">JSMITH</span></td></tr>
<tr><td>Supplier ID</td><td><span id="PV_PO_REQV_VW2_VENDOR_ID$0">0000007189</span></td></tr>
<tr><td>Supplier Name</td><td><span id="VENDOR_NAME1$0">NEW ENGLAND BIOLABS INC</span></td></tr></table>`;
const detailPlain = `<h3>Requisition Lines</h3><table><tr><td>Line Number</td><td>2</td></tr></table><h3>PO information</h3><table>
<tr><td>PO Number</td><td>3000342474</td></tr><tr><td>PO Date</td><td>12/17/2026</td></tr><tr><td>Supplier ID</td><td>0000007189</td></tr><tr><td>Supplier Name</td><td>NEW ENGLAND BIOLABS INC</td></tr></table>`;
const detailFluid = `<h3>PO information</h3><div class="ps_box-group"><div class="ps_box-edit"><label class="ps_box-label">PO Number</label><span class="ps_box-value">3000342474</span></div>
<div class="ps_box-edit"><label class="ps_box-label">PO Date</label><span class="ps_box-value">12/17/2026</span></div>
<div class="ps_box-control"><span class="ps_box-label">Supplier ID</span><span class="ps_box-value">0000007189</span></div>
<div class="ps_box-control"><span class="ps_box-label">Supplier Name</span><span class="ps_box-value">NEW ENGLAND BIOLABS INC</span></div></div>`;
const detailLines = `<div>Requisition: 30000/9300317816</div><div>PO information</div><div>PO Number</div><div>3000342474</div><div>PO Date</div><div>12/17/2026</div><div>Supplier ID</div><div>0000007189</div><div>Supplier Name</div><div>NEW ENGLAND BIOLABS INC</div>`;
const formB = `<html><body><div id="list"><table><tr><th>Request Line</th><th>PO Number</th><th>Supplier Name</th><th></th></tr>
<tr><td>1</td><td>3000111111</td><td>MSE SUPPLIES LLC</td><td><img src="/cs/x/PT_NUI_CHEVRON.png" data-po="3000111111" onclick="openD(this)"></td></tr>
<tr><td>2</td><td>3000222222</td><td>FISHER SCIENTIFIC CO</td><td><img src="/cs/x/PT_NUI_CHEVRON.png" data-po="3000222222" onclick="openD(this)"></td></tr>
<tr><td>3</td><td>3000111111</td><td>MSE SUPPLIES LLC</td><td><img src="/cs/x/PT_NUI_CHEVRON.png" data-po="3000111111" onclick="openD(this)"></td></tr></table></div>
<div id="det" style="display:none"><button id="PT_WORK_PT_BUTTON_BACK" onclick="back()">Back</button><h3>PO information</h3><table>
<tr><td>PO Number</td><td id="d_po"></td></tr><tr><td>PO Date</td><td id="d_dt"></td></tr><tr><td>Supplier ID</td><td id="d_id"></td></tr><tr><td>Supplier Name</td><td id="d_nm"></td></tr></table></div>
<script>window.clicks=0;const D={'3000111111':['12/10/2026','0000011111','MSE SUPPLIES LLC'],'3000222222':['12/12/2026','0000022222','FISHER SCIENTIFIC CO']};
function openD(i){window.parent.__clicks=(window.parent.__clicks||0)+1;const po=i.dataset.po,d=D[po];setTimeout(()=>{d_po.textContent=po;d_dt.textContent=d[0];d_id.textContent=d[1];d_nm.textContent=d[2];list.style.display='none';det.style.display='block';},150)}
function back(){setTimeout(()=>{det.style.display='none';list.style.display='block'},150)}</script></body></html>`;
const rcode = (f) => `suppressMessages(NULL);source("R/site_config.R");source("R/data_store.R");source("R/ui_helpers.R");source("R/auth.R");source("R/requisition_phase2.R");source("R/order_service.R");source("R/erp_suppliers.R");p<-gulab_erp_parse_po_lines(paste(readLines("${f}",warn=FALSE),collapse="\\n"));cat("OUT|",paste(p$po,collapse=","),"|",paste(p$date,collapse=","),"|",paste(p$supplier_id,collapse=","),"|",paste(p$supplier,collapse=","),"|",paste(vapply(p$lines,function(l)l$line,""),collapse=","),sep="")`;
const run = (name, text, want) => { const f = path.join(os.tmpdir(), `v162_${name}.txt`); fs.writeFileSync(f, text);
  const out = execFileSync('Rscript', ['-e', rcode(f)], { encoding: 'utf8', env: { ...process.env, LC_ALL: 'C.UTF-8' } }).trim().split('\n').pop();
  console.log(name, out); if (out !== want) { console.error('FAIL ' + name + ' want ' + want); process.exit(1); } };
(async () => {
  const b = await chromium.launch(); const p = await b.newPage();
  const ev = async () => { await p.waitForTimeout(300); return await p.evaluate(js); };
  await p.setContent(frame(`<html><body>${detailA}<p>Requisition ID 0000111111</p></body></html>`)); const a = await ev();
  run('formA', a, 'OUT|3000342474|12/17/2026|0000007189|NEW ENGLAND BIOLABS INC|1');
  await p.setContent(frame(`<html><body>${detailPlain}</body></html>`)); const a2 = await ev();
  run('formA_plain', a2, 'OUT|3000342474|12/17/2026|0000007189|NEW ENGLAND BIOLABS INC|2');
  await p.setContent(frame(`<html><body>${detailFluid}</body></html>`)); run('formFluid', await ev(), 'OUT|3000342474|12/17/2026|0000007189|NEW ENGLAND BIOLABS INC|1');
  await p.setContent(frame(`<html><body>${detailLines}</body></html>`)); run('formLines', await ev(), 'OUT|3000342474|12/17/2026|0000007189|NEW ENGLAND BIOLABS INC|1');
  await p.setContent(`<html><body><div>Purchase Order Inquiry</div><iframe id="ptifrmtgtframe" srcdoc='${formB.replace(/'/g, '&#39;')}'></iframe></body></html>`);
  const bt = await ev(); const clicks = await p.evaluate(() => window.__clicks);
  run('formB', bt, 'OUT|3000111111,3000222222|12/10/2026,12/12/2026|0000011111,0000022222|MSE SUPPLIES LLC,FISHER SCIENTIFIC CO|1,2,3');
  if (clicks !== 2) { console.error('FAIL formB expected 2 chevron clicks (one per distinct PO), got ' + clicks); process.exit(1); }
  const back = await p.frames()[1].evaluate(() => document.getElementById('list').style.display !== 'none'); if (!back) { console.error('FAIL formB list was not restored'); process.exit(1); }
  await p.setContent(`<html><body><div>This tab is inactive. Return to it to continue.</div></body></html>`); const ina = await ev();
  if (ina.trim() !== '@@INACTIVE') { console.error('FAIL inactive marker: ' + ina); process.exit(1); }
  await b.close(); console.log('PASS: form A (ids + plain cells), form B (list + chevron per PO + Back), inactive marker');
})();
