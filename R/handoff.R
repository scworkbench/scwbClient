# Only plain keys cross process boundaries. Resolve staged aliases after keep()
# and check lifecycle and ownership before handing a key to another analyst.
.keys <- function(ctx, refs) {
  .open(ctx)
  if (inherits(refs, "scwb_ref")) {
    ref <- .resolve(ctx, refs)
    if (ref$state != "retained") .abort("Retain the result with wb$keep() before saving keys.")
    return(ref$key)
  }
  if (!is.list(refs) || !length(refs) || is.null(names(refs)) ||
      anyNA(names(refs)) || any(!nzchar(names(refs))) || anyDuplicated(names(refs)))
    .abort("Supply one retained reference, wb$keep() outputs or a uniquely named list of references.")
  vapply(as.list(refs), function(ref) {
    if (!inherits(ref, "scwb_ref")) .abort("Expected retained references.")
    .keys(ctx, ref)
  }, character(1))
}

.reopen <- function(ctx, keys) {
  .open(ctx)
  if (!is.character(keys) || !length(keys) || anyNA(keys) || any(!nzchar(keys)))
    .abort("Supply the saved character keys from wb$keys().")
  lookup <- function(key) {
    ref <- .get_ref(ctx, unname(key))
    if (ref$state != "retained") .abort("Expected a retained result key. Check wb$results().")
    .resolve(ctx, ref)
  }
  if (is.null(names(keys)) && length(keys) == 1L) return(lookup(keys))
  if (is.null(names(keys)) || anyNA(names(keys)) || any(!nzchar(names(keys))) ||
      anyDuplicated(names(keys))) .abort("Use unique result names for multiple keys.")
  .outputs(.named(lapply(keys, lookup), names(keys)))
}

.retention_plan <- function(ctx, refs, include) {
  .open(ctx)
  if (!is.character(include) || anyNA(include)) .abort("Supply staged keys from wb$plan_keep() in .include.")
  extra <- lapply(include, function(k) .get_ref(ctx, unname(k)))
  refs <- c(refs, extra)
  if (!length(refs) || is.null(ctx$s)) .abort("Choose at least one staged output. Already retained results can be used directly without wb$keep().")
  refs <- lapply(refs, function(x) .resolve(ctx, x))
  if (!all(vapply(refs, function(r) r$state == "staged", logical(1))))
    .abort("Only staged outputs can be retained. Use already retained results directly.")
  keys <- vapply(refs, function(r) r$key, character(1))
  if (anyDuplicated(keys)) .abort("Repeated output selection.")
  plan <- .index(ctx, TRUE)
  plan$selected <- plan$key %in% keys
  list(refs = refs, keys = keys, plan = plan)
}

.edges <- function(ctx, ref, max_edges = 1000000L) {
  x <- .resolve(ctx, ref)
  if (x$kind != "graph" || x$state != "retained")
    .abort("Supply a retained graph. Use wb$keep(graph = result) before exporting.")
  if (!"wb_art_graph_edges" %in% getNamespaceExports("scworkbench"))
    .abort("Install a scworkbench build exporting wb_art_graph_edges().")
  getExportedValue("scworkbench", "wb_art_graph_edges")(ctx$b, x$id, max_edges)
}

.handoff <- function(ctx, required) {
  if (!is.character(required) || anyNA(required) || any(!nzchar(required)))
    .abort("Supply the saved character keys that the next analyst needs.")
  info <- .overview(ctx)
  check <- vapply(required, function(key) {
    if (!key %in% info$retained$key) return("missing or unresolved")
    tryCatch({ .reopen(ctx, unname(key)); "available" }, error = conditionMessage)
  }, character(1), USE.NAMES = FALSE)
  structure(list(required = data.frame(key = unname(required), status = check),
    retained = info$retained, unresolved = info$unresolved, staged = info$staged,
    decisions = info$decisions, decision_reviews = .review_advisory(ctx), sessions = info$sessions,
    paused = info$paused), class = "scwb_handoff")
}

print.scwb_handoff <- function(x, ...) {
  cat(sprintf("Bundle: %d retained, %d unresolved, %d staged in this client, %d decisions\n",
    nrow(x$retained), nrow(x$unresolved), nrow(x$staged), nrow(x$decisions)))
  if (is.null(x$decision_reviews)) cat("Decision review unavailable. Check wb$review_decisions().\n")
  else if (nrow(x$decision_reviews)) {
    cat("Possible changes to decision evidence. Review with wb$review_decisions().\n")
    print(x$decision_reviews, row.names = FALSE)
  }
  if (nrow(x$required)) print(x$required, row.names = FALSE)
  if (nrow(x$unresolved)) {
    cat("Recorded outputs without a reusable binding (review before sharing)\n")
    print(x$unresolved[, c("operation", "output", "key")], row.names = FALSE)
  }
  if (nrow(x$staged)) {
    cat("Staged results remain in the workspace. Review wb$plan_keep() before closing.\n")
    print(x$staged[, c("operation", "output")], row.names = FALSE)
  }
  if (x$paused) cat("Execution paused. Inspect the checkpoint before continuing.\n")
  pending <- x$sessions[!x$sessions$state %in% c("promoted", "discarded"), , drop = FALSE]
  if (nrow(pending)) print(pending[, c("session_id", "state")], row.names = FALSE)
  invisible(x)
}
