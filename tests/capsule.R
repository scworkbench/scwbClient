library(scwbClient)
library(scworkbench)
reject <- function(expr, pattern = "") {
  e <- tryCatch({force(expr); NULL}, error = identity)
  stopifnot(inherits(e, "error"), grepl(pattern, conditionMessage(e), fixed = TRUE))
}
make_bundle <- function() {
  path <- tempfile()
  b <- wb_init_bundle(path)
  ids <- paste0("c", 1:20)
  wb_define_cells(b, ids, metadata = data.frame(cell_id = ids, group = rep(c("A","B"), 10)))
  wb_close_bundle(b)
  path
}
path <- make_bundle()
wb <- scwb_open(path, progress = FALSE)
staged <- wb$ops$core$metadata_cell_vector(source_column = "group", vector_name = "condition")
reject(wb$capsule(inputs = list(group = staged$vector)), "active session")
saved <- wb$keep(group = staged$vector)
keys <- wb$keys(saved)
other <- scwb_open(make_bundle(), progress = FALSE)
reject(other$capsule(inputs = saved), "from this client")
reject(other$capsule(inputs = keys))
other$close()
reject(wb$capsule(inputs = unname(keys)), "uniquely named")
reject(wb$capsule(inputs = list(a = keys, a = keys)), "uniquely named")
reject(wb$capsule(inputs = list(group = "bad")), "Invalid result key")
reject(wb$capsule(inputs = list(group = wb_ref_entity("artifact", saved$group$id))), "from this client")
reject(wb$capsule(family_hint = "decision_note"), "decide")

review <- list(catalog_identity = "scworkbench.operation_catalog",
               catalog_version = as.character(packageVersion("scworkbench")),
               reviewed_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
               decision = "retain_as_capsule")
folder <- tempfile()
dir.create(folder)
script <- file.path(folder, "render.R")
report <- file.path(folder, "report.md")
figure <- file.path(folder, "groups.pdf")
tab <- file.path(folder, "groups.tsv")
writeLines(c('counts <- table(wb$data(saved$group))',
             'writeLines(paste("Groups", length(counts)), report)',
             'pdf(figure)', 'barplot(counts)', 'dev.off()',
             'write.table(counts, tab, sep = "\\t", row.names = FALSE)'), script)
source(script)
outputs <- list(plot = list(path = figure, role = "figure", media_type = "application/pdf"),
                counts = list(path = tab, role = "table", media_type = "text/tab-separated-values"))
register <- function(review) wb$capsule("Groups", saved, script, outputs, "custom_visualization",
  "Render group counts for this dataset.", review, created_by = "test", family_hint = "groups")
reject(register(NULL), "catalog_review")
reject(register(modifyList(review, list(decision = "use_existing_op"))), "CAPSULE_USE_EXISTING_OP")
cap <- register(review)
stopifnot(identical(cap$inputs$input_name, "group"), cap$inputs$entity_id == saved$group$id,
          cap$inputs$entity_kind == "artifact", cap$created_by == "test",
          identical(cap$outputs$role, c("figure", "table")), identical(wb$keys(saved), keys))
reject(register(review), "already exists")
wb$close()
reject(wb$capsule(), "closed")
wb <- scwb_open(path, progress = FALSE)
reject(wb$capsule(inputs = saved), "from this client")
doc <- wb$capsule("Group report", keys, script,
  list(summary = list(path = report, role = "report", media_type = "text/markdown")),
  "dataset_specific_reporting", "Summarize groups for handover.", review)
stopifnot(identical(doc$inputs, cap$inputs), wb$reopen(keys)$group$id == saved$group$id)
wb$close()
wb <- scwb_open(path, read_only = TRUE)
reject(wb$capsule(), "read-only")
wb$close()
b <- wb_open_bundle(path, read_only = TRUE, immutable = FALSE)
stopifnot(nrow(wb_capsules(b)) == 2L,
          identical(readLines(wb_capsule_output_path(b, doc$capsule_id, "summary")), readLines(report)))
wb_close_bundle(b)
