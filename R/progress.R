# A blocking native call cannot poll from the R thread that invoked it.
# Use an independent reader of session metadata, with no bundle handle.
.progress_start <- function(ctx, label, publish = FALSE) {
  if (!ctx$progress) return(NULL)
  tryCatch({
    path <- system.file("monitor", "progress.R", package = "scwbClient", mustWork = TRUE)
    processx::process$new(file.path(R.home("bin"), "Rscript"),
      c("--vanilla", path, as.character(Sys.getpid()), as.character(as.numeric(Sys.time())),
        as.character(ctx$interval), ctx$root, ctx$s$session_id, label,
        if (publish) "publishing" else "operation", as.character(as.numeric(ps::ps_create_time(ps::ps_handle()))), .libPaths()),
      stdout = NULL, stderr = "", cleanup = TRUE)
  }, error = function(e) {
    message("Periodic updates unavailable. Use scwb_status() in another process.")
    NULL
  })
}

.progress_stop <- function(observer) {
  if (!is.null(observer)) try({
    if (observer$is_alive()) observer$kill()
    observer$wait(timeout = 1000)
  }, silent = TRUE)
  invisible(NULL)
}
