library(scwbClient)
library(scworkbench)

changes <- function() {
  msg <- capture.output(scwbClient:::.recovery_error(simpleError("test")), type = "message")
  grep("Since opening", msg, value = TRUE, fixed = TRUE)
}
path <- tempfile()
b <- wb_init_bundle(path)
ids <- paste0("c", 1:20)
wb_define_cells(b, ids, metadata = data.frame(cell_id = ids, group = rep(c("A","B"), 10)))
wb_close_bundle(b)
wb <- scwb_open(path, progress = FALSE)
group <- wb$ops$core$metadata_cell_vector(source_column = "group", vector_name = "condition")
saved <- wb$keep(group = group$vector)
note <- wb$decide("Group labels", "Use recorded labels.", list(condition = saved$group), "test")
stopifnot(length(changes()) == 1L,
  grepl("+1 artifact, +1 recorded run, +1 decision capsule", changes(), fixed = TRUE))
wb$close()

wb <- scwb_open(path, read_only = TRUE)
entry <- wb$decision(note$capsule_id)
ref <- entry$evidence$condition
stopifnot(identical(entry$inputs, note$inputs), identical(entry$fields, note$fields),
          identical(names(entry$evidence), entry$inputs$input_name),
          inherits(ref, "scwb_ref"), ref$kind == "cell_vector",
          ref$key == entry$fields$evidence_keys$condition,
          ref$id == entry$inputs$entity_id, ref$storage == entry$inputs$entity_kind,
          identical(ref$data(), wb$data(wb$get(ref$key))))

# A missing, invalid or misbound key must never substitute another result.
ctx <- scwbClient:::.ref_client(ref)
recover <- function(inputs, keys) scwbClient:::.decision_evidence(ctx, inputs, keys)
inputs <- entry$inputs
keys <- entry$fields$evidence_keys
missing <- list(condition = NULL)
stopifnot(identical(recover(inputs, NULL), missing),
          identical(recover(inputs, list(condition = "bad")), missing),
          identical(recover(transform(inputs, entity_id = "other"), keys), missing),
          identical(recover(transform(inputs, entity_kind = "matrix"), keys), missing))
wb$close()

# Revisions require an explicit target and a complete set of retained evidence.
reject <- function(expr, pattern) {
  e <- tryCatch({force(expr); NULL}, error = identity)
  stopifnot(inherits(e, "error"), grepl(pattern, conditionMessage(e), fixed = TRUE))
}
wb <- scwb_open(path, progress = FALSE)
stopifnot(!length(changes()))
original <- note$capsule_id
reject(wb$keep(), "without wb$keep()")
reject(wb$keep(group = wb$get(ref$key)), "without wb$keep()")
revise <- function(id, evidence, reason = "Use updated labels.") {
  wb$revise_decision(id, "Updated group labels", reason, evidence, "reviewer",
    alternatives = "Keep prior labels.", uncertainty = "Pending review.",
    recorded_by = "scribe", decided_at = "2026-01-01")
}
staged <- wb$ops$core$metadata_cell_vector(source_column = "group", vector_name = "updated")
reject(revise(original, staged$vector), "active session")
updated <- wb$keep(updated = staged$vector)
stopifnot(grepl("+1 artifact, +1 recorded run, 0 decision capsules", changes(), fixed = TRUE))
proof <- list(labels = updated$updated$key)
for (bad in list(NULL, "", " ", NA_character_, c(original, original), 1L))
  reject(revise(bad, proof), "current_decision_id")
reject(revise("unknown", proof), "Unknown decision")
reject(revise(original, NULL), "retained result")
stopifnot(identical(wb$decisions(include_history = TRUE)$capsule_id, original))

replacement <- revise(original, proof)
id <- replacement$capsule_id
stopifnot(id != original, replacement$fields$supersedes == original,
          replacement$fields$recorded_by == "scribe",
          replacement$fields$decided_at == "2026-01-01",
          replacement$fields$alternatives == "Keep prior labels.",
          replacement$fields$uncertainty == "Pending review.",
          identical(replacement$fields$evidence_keys, proof),
          identical(revise(original, proof)$capsule_id, id),
          identical(revise(id, proof)$capsule_id, id))
stopifnot(length(changes()) == 1L,
  grepl("+1 artifact, +1 recorded run, +1 decision capsule", changes(), fixed = TRUE))
reject(revise(original, proof, "A different rationale."), "already superseded")
reject(revise(original, list(labels = ref$key)), "already superseded")
wb$close()

wb <- scwb_open(path, read_only = TRUE)
history <- wb$decisions(include_history = TRUE)
stopifnot(nrow(history) == 2L, identical(wb$decisions()$capsule_id, id),
          wb$decision(original)$superseded_by == id,
          wb$decision(id)$supersedes == original,
          nrow(wb$decisions(for_result = ref$key)) == 0L,
          identical(wb$decisions(for_result = proof$labels)$capsule_id, id))
wb$close()
