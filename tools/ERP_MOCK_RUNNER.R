# Mock ERP host runner for browser tests (SYNTHETIC; never contacts ERP).
# Use: GULAB_ERP_QUEUE_RUNNER_FILE=tools/ERP_MOCK_RUNNER.R on the admin test server (see tools/V150_UI_TEST.js).
options(gulab.erp_queue_runner = function(job, progress) {
  for (v in c(.2, .6)) { progress(v, "mock page"); Sys.sleep(1.5) }
  mk <- function(i, erp) list(key = paste0(erp, "|1"), erp = erp, kind = "line", line = "1", status = "Approved", description = paste("MOCK QUEUE ORDER", i),
    quantity = "1", unit = "EA", amount = "12.50", header_amount = "12.50", project = "", date = "12/16/2026", lead = "", entered_by = "Admin User",
    requester = "Admin User", name = "Admin User", type = "Standard", priority = "", budget = "", read_at = format(Sys.time()))
  r <- list(mk(1, "30000/9300315605"), mk(2, "30000/9300315606")); names(r) <- vapply(r, function(x) x$key, "")
  list(records = r, orders = 2L)
})
