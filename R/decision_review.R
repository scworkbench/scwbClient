.review_decisions <- function(ctx) {
  .open(ctx)
  if (!"wb_decision_candidates" %in% getNamespaceExports("scworkbench"))
    .abort("Update scworkbench for decision review.")
  x <- scworkbench::wb_decision_candidates(ctx$b)
  # Earlier 0.1.14 builds return logical(0) for SQL expressions with no rows.
  if (!nrow(x)) x$original <- x$candidate <- character()
  notes <- .decisions(ctx)
  x$title <- notes$title[match(x$capsule_id, notes$capsule_id)]
  x[c("capsule_id","title","evidence","original","candidate","operation")]
}

# A successful retention must never appear to have failed because of an advisory.
.review_advisory <- function(ctx, snapshot = NULL) {
  tryCatch({
    rows <- .review_decisions(ctx)
    if (!is.null(snapshot)) {
      rows <- rows[startsWith(rows$candidate, paste0(snapshot, "/")), , drop = FALSE]
      if (nrow(rows)) message(length(unique(rows$capsule_id)),
        " current decision(s) reference earlier results. Inspect wb$review_decisions() before handoff.")
    }
    rows
  }, error = function(e) {
    message("Decision review unavailable. ", conditionMessage(e))
    NULL
  })
}

.decision_fields <- function(cap) {
  .named(lapply(cap$parameters, function(x) x$value),
         vapply(cap$parameters, function(x) x$name, ""))
}

.resolve_decision <- function(ctx, review, action, reason, decided_by, rationale) {
  .writable(ctx)
  if (!.text(action) || !action %in% c("preserve","reaffirm","revise"))
    .abort("Choose preserve, reaffirm or revise.")
  reason <- .decision_text(reason, "reason")
  if (!is.data.frame(review) || nrow(review) != 1L)
    .abort("Select one row from wb$review_decisions().")
  pending <- .review_decisions(ctx)
  fields <- c("capsule_id","original","candidate","evidence")
  if (!all(fields %in% names(review)) ||
      !all(vapply(review[fields], .text, logical(1))) ||
      !any(Reduce(`&`, lapply(fields, function(k) pending[[k]] == review[[k]]))))
    .abort("Stale or unknown review. Refresh wb$review_decisions().")
  old <- .decision(ctx, review$capsule_id)
  meta <- .decision_fields(old)
  info <- list(review_action=action, review_reason=reason, reviewed_decision=old$capsule_id,
               original_key=review$original, candidate_key=review$candidate)
  if (action != "revise" && !is.null(rationale))
    .abort("Supply a changed rationale only for revise.")
  if (action == "preserve") {
    return(.decide(ctx, old$title, reason,
      list(original=review$original, candidate=review$candidate),
      decided_by, NULL, NULL, decided_by, NULL, NULL, NULL, info))
  }
  # Validate the recorded keys against the actual immutable input bindings
  # before carrying forward the other evidence.
  keys <- meta$evidence_keys
  ins <- old$inputs
  if (!is.list(keys) || !setequal(names(keys), ins$input_name) ||
      !identical(keys[[review$evidence]], review$original))
    .abort("Cannot recover the original evidence. Use wb$revise_decision() with the current decision ID and full evidence.")
  for (i in seq_len(nrow(ins))) {
    ref <- .retained_ref(ctx, keys[[ins$input_name[i]]])
    if (ref$id != ins$entity_id[i] || ref$storage != ins$entity_kind[i])
      .abort("Recorded evidence key disagrees with the decision binding.")
  }
  keys[[review$evidence]] <- review$candidate
  if (action == "reaffirm") rationale <- meta$rationale
  .decide(ctx, old$title, rationale, keys, decided_by, meta$alternatives,
          meta$uncertainty, decided_by, NULL, NULL, old$capsule_id, info)
}
