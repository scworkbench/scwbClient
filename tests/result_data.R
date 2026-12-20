library(scwbClient)
path <- tempfile("result-data")
b <- scworkbench::wb_init_bundle(path)
ids <- paste0("cell", 1:20)
values <- rep(c("control", "treatment"), 10L)
invisible(scworkbench::wb_define_cells(b, ids, metadata = data.frame(cell_id = ids, group = values)))
scworkbench::wb_close_bundle(b)

wb <- scwb_open(path)
out <- wb$ops$core$metadata_cell_vector(source_column = "group", vector_name = "condition")
expected <- stats::setNames(values, ids)
stopifnot(identical(wb$data(out$vector), expected),
          identical(wb$preview(out$vector, 2), expected[1:2]),
          identical(wb$describe(out$vector)$state, "staged"),
          inherits(wb$load(out$vector), "wb_primitive"))
saved <- wb$keep(condition = out$vector)
stopifnot(identical(wb$data(out$vector), expected),
          identical(wb$describe(saved$condition)$state, "retained"))
wb$close()

wb <- scwb_open(path, read_only = TRUE)
ref <- wb$get(saved$condition$key)
stopifnot(identical(wb$data(ref), expected))
file <- tempfile(fileext = ".csv.gz")
wb$export(ref, file)
tab <- read.csv(file)
stopifnot(identical(tab$cell_id, ids), identical(tab$value, values),
          inherits(try(wb$export(ref, file), silent = TRUE), "try-error"))
wb$close()

wb <- scwb_open(path, read_only = TRUE)
stopifnot(identical(wb$data(wb$reopen(saved$condition$key)), expected),
          inherits(try(wb$keys(saved), silent = TRUE), "try-error"),
          inherits(try(wb$reopen(saved$condition), silent = TRUE), "try-error"))
quiet <- capture.output(g <- wb$guide("metadata_cell_vector", format = "list"))
stopifnot(!length(quiet), is.call(g$call), is.character(g$call_text),
          length(g$outputs) > 0L, identical(g$outputs, g$interface$produces))
wb$close()

family_table <- getFromNamespace(".family_table", "scwbClient")
paths <- scworkbench::wb_prim_space_path_family(rep("fit",2),c("a","b"),
  1:2, c(1L,2L), c(3,5))
stopifnot(identical(names(family_table(paths)), c("space_id","path_id","point","dim","value")))
rel <- scworkbench::wb_prim_relation_family(c("b","a"),c("c1","c2"),
  weight=c(NA_real_,0), distance=c(1,2))
stopifnot(identical(family_table(rel), data.frame(key=c("b","a"),cell_id=c("c1","c2"),
  weight=c(NA_real_,0),distance=c(1,2))))
rel$weight <- 1
stopifnot(inherits(try(family_table(rel),silent=TRUE),"try-error"))
