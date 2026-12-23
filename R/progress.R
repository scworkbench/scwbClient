# A blocking native call cannot poll from the R thread that invoked it.
# Use an independent reader of session metadata, with no bundle handle.
.progress_start <- function(ctx, label, publish = FALSE) {
  if (!ctx$progress) return(NULL)
  tryCatch({
    path <- system.file("monitor", "progress.R", package = "scwbClient", mustWork = TRUE)
    counter <- tempfile("scwb-progress-")
    sample_path <- tempfile(".scwb-sample-", tmpdir = ctx$root)
    process <- processx::process$new(file.path(R.home("bin"), "Rscript"),
      c("--vanilla", path, as.character(Sys.getpid()), as.character(as.numeric(Sys.time())),
        as.character(ctx$interval), ctx$root, ctx$s$session_id, label,
        if (publish) "publishing" else "operation", as.character(as.numeric(ps::ps_create_time(ps::ps_handle()))), counter, sample_path, .libPaths()),
      stdout = NULL, stderr = "", cleanup = TRUE)
    list(process = process, counter = counter, sample_path = sample_path)
  }, error = function(e) {
    message("Periodic updates unavailable. Use scwb_status() in another process.")
    NULL
  })
}

.progress_stop <- function(observer) {
  if (!is.null(observer)) try({
    if (observer$process$is_alive()) observer$process$kill()
    observer$process$wait(timeout = 1000)
    files <- c(observer$counter, observer$sample_path)
    unlink(c(files, paste0(files, ".next")), expand = FALSE)
  }, silent = TRUE)
  invisible(NULL)
}

.with_progress <- function(observer, expr) {
  if (is.null(observer)) return(force(expr))
  last <- NULL
  matrix_active <- FALSE
  next_sample <- 0
  withCallingHandlers(expr, scwb_matrix_progress_clear = function(e) {
    if (matrix_active) {
      try(unlink(observer$counter), silent = TRUE)
      last <<- NULL
      matrix_active <<- FALSE
      next_sample <<- 0
    }
  }, scwb_progress_units = function(e) {
    # Never let a display or temporary storage error change scientific work.
    try(suppressWarnings({
      # Share one sampling budget across interleaved matrix inputs.
      matrix_event <- identical(e$source, "matrix")
      if (matrix_event) {
        now <- proc.time()[["elapsed"]]
        if (matrix_active && now < next_sample && !identical(e$completed, e$total))
          return(invisible(NULL))
        next_sample <<- now + 0.5
      }
      unit <- if (identical(e$completed, "1") && !length(e$total)) sub("s$", "", e$unit) else e$unit
      value <- paste(e$phase, if (length(e$total)) paste0(e$completed, "/", e$total)
                     else e$completed, unit)
      if (!identical(value, last)) {
        tmp <- paste0(observer$counter, ".next")
        writeLines(paste(value, "at", format(Sys.time(), "%Y-%m-%dT%H:%M:%OS3%z")), tmp)
        if (file.rename(tmp, observer$counter)) {
          last <<- value
          matrix_active <<- matrix_event
        }
      }
    }), silent = TRUE)
  })
}
