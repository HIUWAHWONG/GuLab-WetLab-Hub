// Mock PV_PO_LINE_INQ_FL DOM (PO information block inside a same-origin iframe, PeopleSoft row-suffixed ids) -> extractor JS -> R parser.
// Usage: node tools/V162_DOM_TEST.js   (needs playwright and Rscript; run from the app folder)
const { chromium } = require('playwright'); const { execFileSync } = require('child_process'); const fs = require('fs'), os = require('os'), path = require('path');
const src = fs.readFileSync('R/erp_suppliers.R', 'utf8');
const js = JSON.parse(src.match(/gulab_erp_po_extract_js <- ("(?:[^"\\]|\\.)*")/)[1]);
const inner = `<html><body><h3>PO information</h3><table>
<tr><td>PO Number</td><td><span id="PV_PO_REQV_VW2_PO_ID$0">0000123456</span></td></tr>
<tr><td>PO Date</td><td><span id="PV_PO_REQV_VW2_PO_DT$0">12/17/2026</span></td></tr>
<tr><td>PO Status</td><td><span id="PV_PO_REQV_VW2_PO_STATUS$0">Dispatched</span></td></tr>
<tr><td>Buyer</td><td><span id="PV_PO_REQV_VW2_BUYER_ID$0">JSMITH</span></td></tr>
<tr><td>Supplier ID</td><td><span id="PV_PO_REQV_VW2_VENDOR_ID$0">0000008352</span></td></tr>
<tr><td>Supplier Name</td><td><span id="VENDOR_NAME1$0">UNIVERSITY OF CALIFORNIA LOS ANG (UCLA)</span></td></tr>
</table><p>Requisition ID 0000111111</p></body></html>`;
(async () => {
  const b = await chromium.launch(); const p = await b.newPage();
  await p.setContent(`<html><body><div>Purchase Order Inquiry</div><iframe id="ptifrmtgtframe" srcdoc='${inner.replace(/'/g, '&#39;')}'></iframe></body></html>`);
  await p.waitForTimeout(400);
  const text = await p.evaluate(js); await b.close();
  const f = path.join(os.tmpdir(), 'v162_dom.txt'); fs.writeFileSync(f, text);
  const r = `suppressMessages(NULL);source('R/order_service.R',encoding='UTF-8',local=TRUE)`;
  const out = execFileSync('Rscript', ['-e', `source("R/site_config.R");source("R/data_store.R");source("R/ui_helpers.R");source("R/auth.R");source("R/requisition_phase2.R");source("R/order_service.R");p<-gulab_erp_parse_po(paste(readLines("${f}",warn=FALSE),collapse="\\n"));cat(p$po,p$date,p$status,p$buyer,p$supplier_id,p$supplier,sep="|")`], { encoding: 'utf8', env: { ...process.env, LC_ALL: 'C.UTF-8' } });
  const want = '0000123456|12/17/2026|Dispatched|JSMITH|0000008352|UNIVERSITY OF CALIFORNIA LOS ANG (UCLA)';
  console.log(out.trim().split('\n').pop()); if (!out.trim().endsWith(want)) { console.error('FAIL'); process.exit(1); } console.log('PASS: extractor + parser read PO, date, status, buyer, Supplier ID and Name from an iframe DOM');
})();
