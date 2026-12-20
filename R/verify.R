# Let core own the payload, provenance and capsule rules. In particular,
# never bypass its WAL refusal by checkpointing a live writer.
.verify <- function(ctx, required, progress) {
  .open(ctx)
  if (!is.character(required) || anyNA(required) || any(!nzchar(required)))
    .abort("Supply the saved character keys that the next analyst needs.")
  check <- data.frame(key = unname(required), status = rep("unchecked", length(required)))
  core <- scworkbench::wb_bundle_validation_report(ctx$path, level = "content",
                                                    progress = progress)
  blocked <- "SQLITE_ACTIVE_WAL_SNAPSHOT_REQUIRED" %in% core$diagnostics$code
  status <- if (blocked) "blocked" else if (!isTRUE(core$ok)) "error" else core$status
  retained <- unresolved <- NULL
  problem <- NULL
  if (isTRUE(core$ok) && !blocked) {
    index <- tryCatch(.index(ctx, FALSE), error = identity)
    if (inherits(index, "error")) {
      problem <- conditionMessage(index)
      status <- "error"
    } else {
      retained <- index[index$state == "retained", , drop = FALSE]
      unresolved <- index[index$state != "retained", , drop = FALSE]
      check$status <- vapply(check$key, function(key) {
        if (!key %in% retained$key) return("missing or unresolved")
        tryCatch({ .reopen(ctx, key); "available" }, error = conditionMessage)
      }, character(1), USE.NAMES = FALSE)
      if (any(check$status != "available")) status <- "error"
      else if (nrow(unresolved)) status <- "ok_with_warnings"
    }
  }
  structure(list(ok = status %in% c("ok", "ok_with_warnings"), status = status,
    required = check, retained = retained, unresolved = unresolved,
    index_error = problem, diagnostics = core$diagnostics, core = core),
    class = "scwb_verification")
}

print.scwb_verification <- function(x, ...) {
  cat("Bundle content verification", x$status, "\n")
  if (x$status == "blocked")
    cat("Active SQLite WAL. Close writers normally, reopen read-only and retry. Never delete sidecars.\n")
  if (!is.null(x$index_error)) cat("Result index unavailable.", x$index_error, "\n")
  if (!is.null(x$retained))
    cat(nrow(x$retained), "retained,", nrow(x$unresolved), "unresolved outputs\n")
  if (nrow(x$required)) print(x$required, row.names = FALSE)
  if (nrow(x$diagnostics)) {
    print(utils::head(x$diagnostics[c("severity", "code", "entity_id", "message")], 8L),
          row.names = FALSE)
    if (nrow(x$diagnostics) > 8L) cat("See $diagnostics for all findings.\n")
  }
  invisible(x)
}
