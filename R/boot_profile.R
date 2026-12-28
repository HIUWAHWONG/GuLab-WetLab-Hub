# Optional startup profiler. Off unless GULAB_PROFILE_BOOT=1 (then every mark below is recorded and a breakdown table is printed
# once the first browser session has finished initialising). With the flag off, every function here is a cheap no-op.
.gulab_prof <- new.env(parent = emptyenv())
.gulab_prof$on <- identical(Sys.getenv("GULAB_PROFILE_BOOT", ""), "1")
.gulab_prof$t0 <- proc.time()[["elapsed"]]
.gulab_prof$marks <- data.frame(phase = character(), at_ms = numeric(), stringsAsFactors = FALSE)
.gulab_prof$printed <- FALSE
.gulab_prof$detail <- data.frame(item = character(), ms = numeric(), stringsAsFactors = FALSE)
gulab_prof_mark <- function(phase) {
  if (!isTRUE(.gulab_prof$on)) return(invisible(NULL))
  .gulab_prof$marks[nrow(.gulab_prof$marks) + 1L, ] <- list(phase, (proc.time()[["elapsed"]] - .gulab_prof$t0) * 1000)
  invisible(NULL)
}
# Records the duration of one sub-step (for example one sourced file); the slowest ones are listed under the main table.
gulab_prof_detail <- function(item, ms) {
  if (!isTRUE(.gulab_prof$on)) return(invisible(NULL))
  .gulab_prof$detail[nrow(.gulab_prof$detail) + 1L, ] <- list(item, ms)
  invisible(NULL)
}
# Prints "phase | step ms | cumulative ms" and flags every step above 150 ms. Printed once per process unless force = TRUE.
gulab_prof_report <- function(force = FALSE) {
  if (!isTRUE(.gulab_prof$on) || (isTRUE(.gulab_prof$printed) && !force)) return(invisible(NULL))
  m <- .gulab_prof$marks; if (!nrow(m)) return(invisible(NULL))
  .gulab_prof$printed <- TRUE
  m$step_ms <- c(m$at_ms[1], diff(m$at_ms))
  lines <- c("[boot-profile] phase                                   step_ms   total_ms",
             sprintf("[boot-profile] %-38s %8.0f %10.0f%s", m$phase, m$step_ms, m$at_ms, ifelse(m$step_ms > 150, "  <-- >150ms", "")))
  d <- .gulab_prof$detail
  if (nrow(d)) { d <- utils::head(d[order(-d$ms), , drop = FALSE], 6L); lines <- c(lines, "[boot-profile] slowest sub-steps:", sprintf("[boot-profile]   %-36s %8.0f", d$item, d$ms)) }
  message(paste(lines, collapse = "\n"))
  out <- Sys.getenv("GULAB_PROFILE_BOOT_FILE", "")
  if (nzchar(out)) try(utils::write.csv(m, out, row.names = FALSE), silent = TRUE)
  invisible(m)
}
