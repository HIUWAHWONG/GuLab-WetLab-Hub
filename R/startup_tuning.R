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
