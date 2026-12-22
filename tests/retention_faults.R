library(scwbClient)
path <- tempfile()
ids <- paste0("c", 1:20)
b <- scworkbench::wb_init_bundle(path)
invisible(scworkbench::wb_define_cells(b, ids, metadata =
  data.frame(cell_id = ids, group = rep(c("a", "b"), 10L))))
scworkbench::wb_close_bundle(b)
wb <- scwb_open(path, progress = FALSE)
result <- wb$ops$core$metadata_cell_vector(source_column = "group", vector_name = "condition")
workspace <- wb$summary()$workspace
fault <- function(boundary) {
  old <- options(scworkbench.durable_session_fault_hook = function(point) {
    if (point == boundary) stop("injected retention failure")
  })
  on.exit(options(old))
  msg <- tryCatch(wb$keep(result), error = conditionMessage)
  stopifnot(is.character(msg), grepl("injected retention failure", msg),
            grepl(workspace, msg, fixed = TRUE), wb$summary()$paused,
            !grepl("still staged", msg, fixed = TRUE))
  msg
}
msg <- fault("before_promotion_source_lock")
stopifnot(grepl("wb$resume(", msg, fixed = TRUE), grepl("wb$get(key)", msg, fixed = TRUE))
wb$resume(workspace)
stopifnot(identical(wb$get(result$vector$key)$data(), result$vector$data()))
msg <- fault("after_bundle_promotion_before_session_receipt")
stopifnot(grepl("wb$results()", msg, fixed = TRUE), !grepl("wb$resume(", msg, fixed = TRUE),
          result$vector$run %in% wb$history()$run_id)
wb$close()
