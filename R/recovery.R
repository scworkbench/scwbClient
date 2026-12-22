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

# Inspect only published metadata. Never enumerate every run or load payloads.
.snapshot_counts <- function(ctx) {
  heads <- scworkbench::wb_prov_list_heads(ctx$b)
  ctx$had_results <- any(heads$n_artifacts > 0L, na.rm = TRUE)
  sum(heads$n_runs)
}

# Compare committed counts, including superseded decisions. Never do I/O
# from the condition handler or derive counts from attempted calls.
.refresh_counts <- function(ctx) {
  ctx$counts <- tryCatch({
    runs <- .snapshot_counts(ctx)
    m <- scworkbench::wb_manifest(ctx$b)$counts
    notes <- if (isTRUE(m$n_analysis_capsules == 0L)) NULL else .decision_rows(ctx)
    n <- c(cells = m$n_cells, artifacts = m$n_artifacts, runs = runs,
           current = sum(notes$status == "current"), decisions = length(notes$capsule_id))
    if (length(n) == 5L && all(is.finite(n))) n
  }, error = function(e) NULL, warning = function(w) NULL)
  invisible(NULL)
}

.count_delta <- function(ctx) {
  if (is.null(ctx$baseline) || is.null(ctx$counts)) return(NULL)
  d <- (ctx$counts - ctx$baseline)[c("artifacts", "runs", "decisions")]
  if (!any(d != 0)) return(NULL)
  labels <- paste0(c("artifact", "recorded run", "decision capsule"),
                   ifelse(abs(d) == 1, "", "s"))
  paste("Since opening this bundle", paste(paste(ifelse(d == 0, "0", sprintf("%+.0f", d)),
                                             labels), collapse = ", "))
}

.opening_message <- function(ctx) {
  .refresh_counts(ctx)
  ctx$baseline <- ctx$counts
  counts <- NULL
  if (length(ctx$baseline)) {
    n <- ctx$baseline[1:4]
    counts <- paste(paste(format(n, big.mark = ",", trim = TRUE, scientific = FALSE),
      paste0(c("cell", "artifact", "recorded run", "current decision"),
             ifelse(n == 1, "", "s"))), collapse = ", ")
  }
  message("Opened ", encodeString(basename(ctx$path), quote = '"'),
          if (length(counts)) paste0(" (", counts, ")") else "",
          if (isTRUE(ctx$had_results))
            "\nReuse retained results with wb$results() and wb$get(key). Inspect runs with wb$history().")
}

.reuse_call <- function(ref) {
  paste0("wb$get(", encodeString(ref$key, quote = '"'), ")")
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
    if (is.null(ctx$had_results))
      tryCatch(.snapshot_counts(ctx), error = function(e) NULL)
    .recovery_clients()
    .recovery_registry$refs <- c(.recovery_registry$refs, list(rlang::new_weakref(ctx)))
    ctx$advice <- TRUE
  }
  invisible(TRUE)
}

.recovery_hint <- function(ctx) {
  advice <- .count_delta(ctx)
  if (isTRUE(ctx$had_results) || length(ctx$saved))
    advice <- c(advice, "Check retained results with wb$results() and wb$get(key) before rerunning.")
  if (length(ctx$recent)) {
    recent <- vapply(ctx$recent, function(ref)
      paste0(ref$operation, "$", ref$output, " = ", .reuse_call(ref)), character(1))
    advice <- c(advice, paste0("Recently retained by this client (", length(ctx$saved),
      " saved in total)\n  ", paste(recent, collapse = "\n  ")))
  }
  if (ctx$paused) {
    advice <- c(advice, "Check wb$sessions() and wb$history() before resuming.")
  } else if (length(ctx$s$runs)) {
    advice <- c(advice, paste0("Inspect wb$staged(). After reopening, check wb$sessions() ",
      "and use wb$resume(workspace) for the matching workspace."))
  }
  if (!length(advice)) return(character())
  paste("[scworkbench]", encodeString(ctx$path, quote = '"'), paste(advice, collapse = "\n"))
}

.recovery_error <- function(e) {
  # Do not signal a second condition, invoke a restart or change options(error).
  tryCatch({
    clients <- .recovery_clients()
    paths <- vapply(clients, function(ctx) ctx$path, character(1))
    detailed <- vapply(clients, function(ctx)
      length(ctx$recent) > 0L || ctx$paused || length(ctx$s$runs) > 0L, logical(1))
    clients <- clients[detailed | !paths %in% paths[detailed]]
    hints <- unique(unlist(lapply(clients, .recovery_hint), use.names = FALSE))
    if (length(hints)) cat(hints, sep = "\n", file = stderr())
  }, error = function(...) NULL, warning = function(...) NULL)
  invisible(NULL)
}
