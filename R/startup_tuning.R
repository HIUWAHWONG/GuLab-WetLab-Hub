# Startup tuning helpers (v1.13.0).

# Pauses R's just-in-time byte-compiler until the next browser flush of this session (or `max_s` seconds, whichever is first), then
# restores the previous level. Every session creates fresh observer/render closures; compiling each one the moment it first runs
# cost several seconds per sign-in, while interpreting a closure that runs once or twice is cheaper than compiling it. Closures
# that keep running are compiled normally once the pause ends. GULAB_JIT_PAUSE=0 turns the pause off.
.gulab_jit <- new.env(parent = emptyenv()); .gulab_jit$saved <- NULL
gulab_jit_pause <- function(session, max_s = 8) {
  if (identical(Sys.getenv("GULAB_JIT_PAUSE", "1"), "0")) return(invisible(FALSE))
  if (is.null(.gulab_jit$saved)) .gulab_jit$saved <- compiler::enableJIT(0)
  restore <- function() {
    if (!is.null(.gulab_jit$saved)) { compiler::enableJIT(.gulab_jit$saved); .gulab_jit$saved <- NULL }
  }
  session$onFlushed(restore, once = TRUE)
  later::later(restore, max_s)
  invisible(TRUE)
}

# Renders the page once in the background right after the port opens, so the first visitor does not pay for the one-time Bootstrap
# theme (Sass) compilation. Failure is harmless: the page is then rendered on the first request as before.
gulab_prewarm_ui <- function(ui_obj, delay = 0.05) {
  if (identical(Sys.getenv("GULAB_PREWARM_UI", "1"), "0")) return(invisible(FALSE))
  later::later(function() {
    t0 <- proc.time()[["elapsed"]]
    tryCatch(htmltools::renderTags(ui_obj), error = function(e) NULL)
    gulab_prof_mark(sprintf("ui pre-render (background, %.0f ms)", (proc.time()[["elapsed"]] - t0) * 1000))
  }, delay)
  invisible(TRUE)
}

# v1.14.0: idle-time warm-up. After the first screen is ready, the data tables are read and the most used page modules are started one at
# a time in the background, so the first visit to those pages does not pay for it. Each step runs in its own tick, skips itself when the
# session has ended, and a failure is harmless (the page then starts on its first visit as before).
# GULAB_PRELOAD_DATA=0 turns the table preload off; GULAB_PREWARM_MODULES=0 turns the module warm-up off.
gulab_idle_warmup <- function(session, store, pages = c("inventory", "requisitions", "ln2_1", "ln2_2", "physical_count"), gap = 0.6) {
  steps <- list()
  if (!identical(Sys.getenv("GULAB_PRELOAD_DATA", "1"), "0")) steps[[length(steps) + 1L]] <- function() ensure_all_data_loaded(store)
  if (!identical(Sys.getenv("GULAB_PREWARM_MODULES", "1"), "0")) for (pg in pages) local({
    p <- pg
    steps[[length(steps) + 1L]] <<- function() if (is.function(store$start_page_module)) store$start_page_module(p)
  })
  if (!length(steps)) return(invisible(FALSE))
  run <- function(i) {
    if (i > length(steps) && exists("gulab_prof_report")) { tryCatch(gulab_prof_report(force = TRUE), error = function(e) NULL); return(invisible()) }
    if (i > length(steps) || isTRUE(session$isClosed())) return(invisible())
    t0 <- proc.time()[["elapsed"]]
    shiny::withReactiveDomain(session, tryCatch(shiny::isolate(steps[[i]]()), error = function(e) { if (nzchar(Sys.getenv("GULAB_PROFILE_BOOT"))) message("[warm-up] step ", i, " failed: ", conditionMessage(e)); NULL }))
    if (nzchar(Sys.getenv("GULAB_PROFILE_BOOT"))) message(sprintf("[warm-up] step %d done (%.0f ms)", i, (proc.time()[["elapsed"]] - t0) * 1000))
    if (exists("gulab_prof_mark")) gulab_prof_mark(sprintf("idle warm-up step %d (%.0f ms)", i, (proc.time()[["elapsed"]] - t0) * 1000))
    later::later(function() run(i + 1L), gap)
  }
  later::later(function() run(1L), 1.5)
  invisible(TRUE)
}
