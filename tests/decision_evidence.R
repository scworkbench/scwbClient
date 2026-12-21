library(scwbClient)
library(scworkbench)

path <- tempfile()
b <- wb_init_bundle(path)
ids <- paste0("c", 1:20)
wb_define_cells(b, ids, metadata = data.frame(cell_id = ids, group = rep(c("A","B"), 10)))
wb_close_bundle(b)
wb <- scwb_open(path, progress = FALSE)
group <- wb$ops$core$metadata_cell_vector(source_column = "group", vector_name = "condition")
saved <- wb$keep(group = group$vector)
note <- wb$decide("Group labels", "Use recorded labels.", list(condition = saved$group), "test")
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
