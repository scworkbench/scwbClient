# R has no selective removal API for global handlers. Install once and
# keep only weak links to participating clients.
.recovery_registry <- new.env(parent = emptyenv())

.recovery_clients <- function() {
  refs <- .recovery_registry$refs
  live <- vapply(refs, function(ref) {
    ctx <- rlang::wref_key(ref)
    !is.null(ctx) && !ctx$closed && ctx$pid == Sys.getpid() && isTRUE(ctx$advice)
  }, logical(1))
  .recovery_registry$refs <- refs[live]
  lapply(refs[live], rlang::wref_key)
}

.recovery_enable <- function(ctx, enabled, top_level) {
  .open(ctx)
  if (!is.logical(enabled) || length(enabled) != 1L || is.na(enabled))
    .abort("Set enabled to TRUE or FALSE.")
  if (!enabled) {
    ctx$advice <- FALSE
    return(invisible(FALSE))
  }
  # R rejects registration under local condition handlers, even tryCatch
  # around registration itself. Only install from a top-level expression.
  if (top_level && !any(vapply(globalCallingHandlers(), identical, logical(1), .recovery_error)))
    globalCallingHandlers(error = .recovery_error)
  if (!isTRUE(ctx$advice)) {
    # Never ask a possibly failing database for history inside the handler.
    ctx$had_results <- tryCatch(
      any(scworkbench::wb_prov_list_heads(ctx$b)$n_artifacts > 0L, na.rm = TRUE),
      error = function(e) FALSE)
    .recovery_clients()
    .recovery_registry$refs <- c(.recovery_registry$refs, list(rlang::new_weakref(ctx)))
    ctx$advice <- TRUE
  }
  invisible(TRUE)
}

.recovery_hint <- function(ctx) {
  advice <- character()
  if (isTRUE(ctx$had_results) || length(ctx$saved))
    advice <- "Check retained results with wb$results() and wb$get(key) before rerunning."
  if (ctx$paused) {
    advice <- c(advice, "Check wb$sessions() and wb$history() before resuming.")
  } else if (length(ctx$s$runs)) {
    advice <- c(advice, paste0("Inspect wb$staged(). After reopening, check wb$sessions() ",
      "and use wb$resume(workspace) for the matching workspace."))
  }
  if (!length(advice)) return(character())
  paste("[scworkbench]", encodeString(ctx$path, quote = '"'), paste(advice, collapse = " "))
}

.recovery_error <- function(e) {
  # Do not signal a second condition, invoke a restart or change options(error).
  tryCatch({
    hints <- unique(unlist(lapply(.recovery_clients(), .recovery_hint), use.names = FALSE))
    if (length(hints)) cat(hints, sep = "\n", file = stderr())
  }, error = function(...) NULL, warning = function(...) NULL)
  invisible(NULL)
}
