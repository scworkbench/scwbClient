library(scwbClient)
path <- tempfile()
ids <- paste0("c", 1:20)
b <- scworkbench::wb_init_bundle(path)
invisible(scworkbench::wb_define_cells(b, ids, metadata =
  data.frame(cell_id = ids, group = rep(c("a", "b"), 10L))))
scworkbench::wb_close_bundle(b)
wb <- scwb_open(path, progress = FALSE)
generate <- function(name) wb$ops$core$metadata_cell_vector(source_column = "group", vector_name = name)
failure <- function(expr, ...) {
  msg <- tryCatch({ force(expr); "" }, error = conditionMessage)
  for (part in c(...)) if (!grepl(part, msg, fixed = TRUE)) stop(msg)
  invisible(msg)
}
result <- generate("condition")
markers <- result$vector
before <- wb$staged()
workspace <- wb$summary()$workspace
failure(wb$keep(markers, id = "cluster_markers"), "wb$keep(cluster_markers = markers)",
        "still staged", workspace, "wb$resume(", "wb$staged()", "wb$get(key)")
failure(wb$keep(result$vector, id = "condition"), "wb$keep(condition = result$vector)")
failure(wb$keep(result, markers), "Repeated")
failure(wb$plan_keep(result, .include = markers$key), "Repeated")
other <- scwb_open(path, read_only = TRUE)
failure(other$plan_keep(result), "another client")
other$close()
stopifnot(identical(before, wb$staged()), !wb$summary()$paused)
wb$close()
wb <- scwb_open(path, progress = FALSE)
wb$resume(workspace)
recovered <- wb$get(markers$key)
saved <- wb$keep(recovered)
stopifnot(inherits(saved, "scwb_ref"), identical(saved$run, markers$run),
          identical(wb$get(saved$key)$data(), saved$data()))

a <- generate("first")
b <- generate("second")
failure(wb$plan_keep(a, b), "unique output names")
failure(wb$keep(x = a$vector, x = b$vector), "unique output names")
pair <- structure(list(first = a$vector, second = b$vector), class = "scwb_outputs")
failure(wb$keep(pair, id = "both"), "wb$keep(pair)")
stopifnot(all(wb$plan_keep(pair)$selected))
kept <- wb$keep(pair)
stopifnot(inherits(kept, "scwb_outputs"), identical(names(kept), names(pair)),
          identical(kept$first$run, a$vector$run), identical(kept$second$run, b$vector$run))

one <- generate("third")
saved <- wb$keep(one)
stopifnot(inherits(saved, "scwb_outputs"), identical(names(saved), names(one)))
fourth <- generate("fourth")
saved <- wb$keep(fourth$vector, .include = character())
stopifnot(inherits(saved, "scwb_outputs"), identical(names(saved), names(fourth)))
wb$close()
