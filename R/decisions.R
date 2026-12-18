# Documentary capsules use the same public bindings as other retained evidence.
.decision_text <- function(x, field) {
  if (!.text(x) || !nzchar(trimws(x)) || is.object(x))
    .abort(field, " must be a nonblank character string.")
  enc2utf8(unname(x))
}

.decision_rows <- function(ctx) {
  .open(ctx)
  rows <- scworkbench::wb_capsules(ctx$b)
  rows[which(rows$family_hint == "decision_note"), , drop = FALSE]
}

.decision_ref <- function(ctx, x) {
  if (.text(x)) x <- .get_ref(ctx, x)
  ref <- .resolve(ctx, x)
  if (ref$state != "retained")
    .abort("Decision evidence must be retained. Use wb$keep() first.")
  ref
}

.decisions <- function(ctx, for_result = NULL) {
  rows <- .decision_rows(ctx)
  if (!is.null(for_result)) {
    ref <- .decision_ref(ctx, for_result)
    rows <- rows[vapply(rows$capsule_id, function(id) {
      inputs <- scworkbench::wb_capsule_inputs(ctx$b, id)
      kinds <- if (ref$kind == "model_ref") c("artifact", "model") else ref$storage
      any(inputs$entity_kind %in% kinds & inputs$entity_id == ref$id)
    }, logical(1)), , drop = FALSE]
  }
  data.frame(capsule_id = rows$capsule_id, title = rows$name,
             registered_at = rows$registered_at, stringsAsFactors = FALSE)
}

.decision_id <- function(ctx, id) {
  id <- .decision_text(id, "capsule_id")
  if (!id %in% .decision_rows(ctx)$capsule_id)
    .abort("Unknown decision. Choose a capsule_id from wb$decisions().")
  id
}

.decision <- function(ctx, id) {
  cap <- scworkbench::wb_capsule(ctx$b, .decision_id(ctx, id))
  out <- cap$outputs
  reports <- which(out$role == "report" & out$media_type %in% c("text/markdown", "text/plain"))
  cap$reports <- .named(lapply(out$output_name[reports], function(name) {
    path <- scworkbench::wb_capsule_output_path(ctx$b, id, name)
    paste(readLines(path, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  }), out$output_name[reports])
  cap
}

.decide <- function(ctx, title, rationale, evidence, decided_by, alternatives,
                    uncertainty, recorded_by, decided_at, correction_of) {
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
  refs <- lapply(as.list(evidence), function(x) .decision_ref(ctx, x))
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
  if (!is.null(correction_of)) {
    fields$correction_of <- .decision_id(ctx, correction_of)
    links <- list(list(type = "correction_of", capsule_id = fields$correction_of))
  }
  fields$evidence_keys <- as.list(.named(unname(keys), names(refs)))
  lines <- c(paste("#", title), "", rationale, "", paste("Decided by", decided_by),
    paste("Recorded by", recorded_by),
    if (!is.null(decided_at)) paste("Decision date", fields$decided_at),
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
  scworkbench::wb_capsule_register(ctx$b, name = title, description = rationale,
    inputs = inputs, script = script, outputs = list(decision = list(path = report,
      role = "report", media_type = "text/markdown")), parameters = fields,
    created_by = recorded_by, purpose = "dataset_specific_reporting",
    rationale = "Document a judgment about retained evidence without transforming it.",
    catalog_review = review, family_hint = "decision_note", relationships = links)
}
