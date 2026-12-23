# Report only while this invocation's parent is alive. Never open SQLite.
monitor <- function(args) {
  .libPaths(args[-seq_len(10L)])
  parent <- ps::ps_handle(as.integer(args[1]))
  start <- as.numeric(args[2])
  if (abs(as.numeric(ps::ps_create_time(parent)) - as.numeric(args[8])) > 0.001) return()
  interval <- as.numeric(args[3])
  elapsed <- function() max(0, as.numeric(Sys.time()) - start)
  previous <- NULL
  deadline <- interval
  repeat {
    Sys.sleep(max(0, deadline - elapsed()))
    if (!ps::ps_is_running(parent)) return()
    detail <- "publishing"
    if (args[7] == "operation") {
      rows <- scworkbench::wb_session_status(args[4])
      row <- rows[which(rows$session_id == args[5]), , drop = FALSE]
      detail <- "awaiting operation status"
      if (nrow(row) == 1L && identical(row$op_name, args[6])) {
        detail <- row$state
        if (identical(detail, "running") && !is.null(row$phase) && !is.na(row$phase))
          detail <- paste(row$phase, "| last change", row$last_activity)
      }
    }
    # The worker replaces one private file atomically when units advance.
    # An unchanged timestamp is not evidence that the worker is making progress.
    counter <- tryCatch(suppressWarnings(readLines(args[9], n = 1L, warn = FALSE)),
                        error = function(e) character())
    if (length(counter)) detail <- paste(detail, "| last measured", counter)
    # Mirror only changed observations on the heartbeat, never per block.
    if (args[7] == "operation" && nrow(row) == 1L &&
        identical(row$state, "running") && identical(row$op_name, args[6])) {
      sample <- if (length(counter)) c(row$session_id, row$run_id, row$started_at, counter)
      if (!identical(sample, previous)) try(suppressWarnings({
        if (is.null(sample)) {
          unlink(args[10], expand = FALSE)
          previous <- NULL
        } else {
          tmp <- paste0(args[10], ".next")
          writeLines(sample, tmp)
          if (file.rename(tmp, args[10])) previous <- sample
        }
      }), silent = TRUE)
    }
    message(sprintf("[scwb] %s | %s | %.0f s elapsed", args[6], detail, elapsed()))
    deadline <- elapsed() + interval
  }
}
try(monitor(commandArgs(TRUE)), silent = TRUE)
