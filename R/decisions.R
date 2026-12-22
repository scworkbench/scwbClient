# Documentary capsules use the same public bindings as other retained evidence.
.decision_text <- function(x, field) {
  if (!.text(x) || !nzchar(trimws(x)) || is.object(x))
    .abort(field, " must be a nonblank character string.")
  enc2utf8(unname(x))
}

.decision_rows <- function(ctx) {
  .open(ctx)
  rows <- scworkbench::wb_capsules(ctx$b)
  rows <- rows[which(rows$family_hint == "decision_note"), , drop = FALSE]
  if (!"supersedes" %in% names(rows)) {
    # Older cores cannot distinguish historical decisions.
    if (nrow(rows) && any(vapply(rows$capsule_id, function(id)
      "supersedes" %in% scworkbench::wb_capsule(ctx$b, id)$relationships$relationship_type,
      logical(1)))) .abort("Update scworkbench to read superseded decisions.")
    rows$supersedes <- rows$superseded_by <- rep(NA_character_, nrow(rows))
  }
  rows$status <- ifelse(is.na(rows$superseded_by), "current", "superseded")
  rows$title <- rows$name
  rows$rationale <- if (nrow(rows)) rows$description else character()
  # Only remove the exact registry suffix for the recorded predecessor.
  for (i in which(!is.na(rows$supersedes))) {
    suffix <- .revision_suffix(rows$supersedes[i])
    if (endsWith(rows$name[i], suffix))
      rows$title[i] <- substr(rows$name[i], 1L, nchar(rows$name[i]) - nchar(suffix))
  }
  rows
}

.revision_suffix <- function(id) paste0(" [revision of ", id, "]")

.decisions <- function(ctx, for_result = NULL, include_history = FALSE) {
  if (!isTRUE(include_history) && !isFALSE(include_history))
    .abort("include_history must be TRUE or FALSE.")
  rows <- .decision_rows(ctx)
  if (!include_history) rows <- rows[is.na(rows$superseded_by), , drop = FALSE]
  if (!is.null(for_result)) {
    ref <- .retained_ref(ctx, for_result)
    rows <- rows[vapply(rows$capsule_id, function(id) {
      inputs <- scworkbench::wb_capsule_inputs(ctx$b, id)
      kinds <- if (ref$kind == "model_ref") c("artifact", "model") else ref$storage
      any(inputs$entity_kind %in% kinds & inputs$entity_id == ref$id)
    }, logical(1)), , drop = FALSE]
  }
  rownames(rows) <- NULL
  rows[c("capsule_id", "title", "rationale", "registered_at", "status", "supersedes", "superseded_by")]
}

.decision_id <- function(ctx, id) {
  id <- .decision_text(id, "capsule_id")
  if (!id %in% .decision_rows(ctx)$capsule_id)
    .abort("Unknown decision. Choose a capsule_id from wb$decisions().")
  id
}

.decision_content <- function(cap) {
  cap$fields <- .decision_fields(cap)
  cap$capsule_rationale <- cap$rationale
  cap$rationale <- if (is.null(cap$fields$rationale)) cap$description else cap$fields$rationale
  cap
}

# External decisions can bind entities without recording a client result key.
# Keep the binding visible even when we cannot safely reopen its result.
.decision_evidence <- function(ctx, inputs, keys) {
  labels <- inputs$input_name
  .named(lapply(seq_len(nrow(inputs)), function(i) {
    label <- labels[i]
    if (!is.list(keys) || sum(names(keys) %in% label) != 1L) return(NULL)
    key <- keys[[label]]
    if (!.text(key)) return(NULL)
    ref <- tryCatch(.retained_ref(ctx, key), error = function(e) NULL)
    if (is.null(ref) || !identical(ref$key, key) ||
        !identical(ref$id, inputs$entity_id[i])) return(NULL)
    kind <- inputs$entity_kind[i]
    if (identical(kind, ref$storage) ||
        (identical(kind, "model") && ref$kind == "model_ref")) ref
  }), labels)
}

.decision <- function(ctx, id) {
  cap <- scworkbench::wb_capsule(ctx$b, .decision_id(ctx, id))
  rows <- .decision_rows(ctx)
  i <- match(id, rows$capsule_id)
  for (field in c("title", "status", "supersedes", "superseded_by"))
    cap[[field]] <- rows[[field]][i]
  cap <- .decision_content(cap)
  cap$evidence <- .decision_evidence(ctx, cap$inputs, cap$fields[["evidence_keys"]])
  all <- scworkbench::wb_capsules(ctx$b)
  reviews <- all$capsule_id[which(all$family_hint == "decision_review")]
  cap$preserved_branches <- Filter(Negate(is.null), lapply(reviews, function(key) {
    record <- scworkbench::wb_capsule(ctx$b, key)
    links <- record$relationships
    if (any(links$relationship_type == "preserves" & links$related_capsule_id == id))
      record
  }))
  out <- cap$outputs
  reports <- which(out$role == "report" & out$media_type %in% c("text/markdown", "text/plain"))
  cap$reports <- .named(lapply(out$output_name[reports], function(name) {
    path <- scworkbench::wb_capsule_output_path(ctx$b, id, name)
    paste(readLines(path, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  }), out$output_name[reports])
  cap
}

# Compare the actual bindings as well as recorded keys. The ordered labels
# appear in the report. Never infer equivalence from title or prose alone.
.same_decision <- function(cap, fields, refs, links) {
  recorded <- .decision_fields(cap)
  inputs <- cap$inputs
  relationships <- cap$relationships
  identical(recorded, fields) &&
    identical(cap$description, fields$rationale) &&
    identical(cap$created_by, fields$recorded_by) &&
    identical(inputs$input_name, names(refs)) &&
    identical(inputs$entity_kind, unname(vapply(refs, function(x) x$storage, ""))) &&
    identical(inputs$entity_id, unname(vapply(refs, function(x) x$id, ""))) &&
    nrow(relationships) == length(links) &&
    all(vapply(seq_along(links), function(i)
      identical(relationships$relationship_type[i], links[[i]]$type) &&
      identical(relationships$related_capsule_id[i], links[[i]]$capsule_id), logical(1)))
}

.decide <- function(ctx, title, rationale, evidence, decided_by, alternatives,
                    uncertainty, recorded_by, decided_at, correction_of, supersedes, review_info = NULL) {
  .writable(ctx)
  .check_catalog(ctx)
  if (!is.null(ctx$s))
    .abort("Finish the active session with wb$keep() before recording a decision.")
  title <- .decision_text(title, "title")
  rationale <- .decision_text(rationale, "rationale")
  decided_by <- .decision_text(decided_by, "decided_by")
  recorded_by <- .decision_text(recorded_by, "recorded_by")
  fields <- list(decided_by = decided_by, rationale = rationale, recorded_by = recorded_by)
  optional <- list(decided_at = decided_at, alternatives = alternatives, uncertainty = uncertainty)
  for (n in names(optional)) if (!is.null(optional[[n]]))
    fields[[n]] <- .decision_text(optional[[n]], n)
  if (inherits(evidence, "scwb_ref") || .text(evidence)) evidence <- list(evidence)
  if (!is.list(evidence) || !length(evidence))
    .abort("Supply at least one retained result as evidence.")
  refs <- lapply(as.list(evidence), function(x) .retained_ref(ctx, x))
  keys <- vapply(refs, function(x) x$key, "")
  if (anyDuplicated(keys)) .abort("Repeated decision evidence.")
  labels <- names(refs)
  if (is.null(labels)) labels <- rep("", length(refs))
  if (anyNA(labels) || any(grepl("[[:cntrl:]]", labels))) .abort("Invalid evidence label.")
  bare <- !nzchar(labels)
  labels[bare] <- vapply(refs[bare], function(x) x$output, "")
  names(refs) <- make.unique(labels)
  inputs <- lapply(refs, function(x) scworkbench::wb_ref_entity(x$storage, x$id))
  links <- list()
  family <- "decision_note"
  fields <- c(fields, review_info)
  registry_name <- title
  current <- .decisions(ctx)
  if (!is.null(supersedes)) {
    if (!is.null(correction_of)) .abort("Choose either supersedes or correction_of.")
    if (!"supersedes" %in% names(scworkbench::wb_capsules(ctx$b)))
      .abort("Update scworkbench to support decision supersession.")
    supersedes <- .decision_id(ctx, supersedes)
    registry_name <- paste0(title, .revision_suffix(supersedes))
    fields$supersedes <- supersedes
    links <- list(list(type = "supersedes", capsule_id = supersedes))
  }
  conflict <- current$capsule_id[current$title == title]
  if (identical(review_info$review_action, "preserve")) {
    family <- "decision_review"
    registry_name <- paste("Preserved branch", review_info$reviewed_decision,
                           refs[[1]]$id, refs[[2]]$id)
    links <- list(list(type = "preserves", capsule_id = review_info$reviewed_decision))
  }
  if (!is.null(correction_of)) {
    fields$correction_of <- .decision_id(ctx, correction_of)
    links <- list(list(type = "correction_of", capsule_id = fields$correction_of))
  }
  fields$evidence_keys <- as.list(.named(unname(keys), names(refs)))
  if (family == "decision_note" && length(conflict) == 1L) {
    cap <- scworkbench::wb_capsule(ctx$b, conflict)
    if (.same_decision(cap, fields, refs, links)) return(.decision_content(cap))
    # A caller may refresh the current ID on every run. Ignore only the
    # version pointer, never a correction, review or changed evidence.
    if (identical(conflict, supersedes) && is.null(review_info)) {
      previous <- current$supersedes[match(conflict, current$capsule_id)]
      expected <- fields
      expected$supersedes <- if (!is.na(previous)) previous
      prior <- if (is.na(previous)) list() else list(list(type="supersedes", capsule_id=previous))
      if (.same_decision(cap, expected, refs, prior)) return(.decision_content(cap))
    }
  }
  if (!is.null(supersedes) && !supersedes %in% current$capsule_id)
    .abort("Decision already superseded. Check wb$decisions() and pass the current capsule_id to wb$revise_decision().")
  if (family == "decision_note" && length(setdiff(conflict, supersedes)))
    .abort("Decision already exists. Review wb$decision(\"", conflict[1L],
           "\"). To replace it, supply the full evidence and call wb$revise_decision() with current_decision_id = \"", conflict[1L], "\".")
  lines <- c(paste("#", title), "", rationale, "", paste("Decided by", decided_by),
    paste("Recorded by", recorded_by),
    if (!is.null(review_info)) c(paste("Review", review_info$review_action, review_info$reviewed_decision),
      paste("Reason", review_info$review_reason), paste("Original", review_info$original_key),
      paste("Candidate", review_info$candidate_key)),
    if (!is.null(decided_at)) paste("Decision date", fields$decided_at),
    if (!is.null(supersedes)) paste("Supersedes", supersedes),
    if (!is.null(correction_of)) paste("Corrects", fields$correction_of),
    if (!is.null(alternatives)) c("", "## Alternatives", fields$alternatives),
    if (!is.null(uncertainty)) c("", "## Uncertainty", fields$uncertainty),
    "", "## Evidence", paste0("- ", names(refs), "  `", keys, "`"))
  tmp <- tempfile("scwb-decision-")
  if (!dir.create(tmp, mode = "0700")) .abort("Cannot prepare decision report.")
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  script <- file.path(tmp, "render.R")
  report <- file.path(tmp, "decision.md")
  # Serialize the supplied prose as data. Never evaluate text supplied by a user.
  render <- call("writeLines", enc2utf8(lines), "decision.md", useBytes = TRUE)
  writeLines(deparse(render), script, useBytes = TRUE)
  writeLines(enc2utf8(lines), report, useBytes = TRUE)
  ops <- scworkbench::wb_list_ops()
  if (is.data.frame(ops)) ops <- ops$op_name
  review <- list(catalog_identity = "scworkbench.operation_catalog",
    catalog_version = as.character(utils::packageVersion("scworkbench")),
    reviewed_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    candidate_op_names = intersect(unique(vapply(refs, function(x) x$operation, "")), ops),
    decision = "retain_as_capsule")
  ctx$counts <- NULL
  cap <- scworkbench::wb_capsule_register(ctx$b, name = registry_name, description = rationale,
    inputs = inputs, script = script, outputs = list(decision = list(path = report,
      role = "report", media_type = "text/markdown")), parameters = fields,
    created_by = recorded_by, purpose = "dataset_specific_reporting",
    rationale = "Document a judgment about retained evidence without transforming it.",
    catalog_review = review, family_hint = family, relationships = links)
  if (!is.null(ctx$baseline)) .refresh_counts(ctx)
  .decision_content(cap)
}
