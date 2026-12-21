# Rscript tools/matrix_progress.R with scwbStatistics installed.
# Pause on the first observation and after reset to exercise the real monitor.
library(scwbClient)
path <- tempfile()
m <- Matrix::Matrix(matrix(rep(c(0, 1, 2), 11), 3, 11,
  dimnames = list(paste0("g", 1:3), paste0("c", 1:11))), sparse = TRUE)
b <- scworkbench::wb_init_bundle(path)
invisible(scworkbench::wb_define_cells(b, colnames(m)))
invisible(scworkbench::wb_attach_matrix(b, "counts", m, feature_type = "gene"))
scworkbench::wb_close_bundle(b)
w <- scwb_open(path, packs = "scwbStatistics", interval = 1)
counts <- character()
cleared <- FALSE
result <- withCallingHandlers(
  w$ops$scwbstatistics$matrix_cell_totals(matrix = "counts", chunk_size = 4L),
  scwb_progress_units = function(e) {
    if (!identical(e$source, "matrix")) return()
    stopifnot(e$unit == "cells", e$total == "11", !cleared)
    counts <<- c(counts, e$completed)
    if (length(counts) == 1L) Sys.sleep(3)
  },
  scwb_matrix_progress_clear = function(e) {
    cleared <<- TRUE
    Sys.sleep(2)
  })
stopifnot(identical(counts, c("4", "8", "11")), cleared)
w$close()
cat("PASS matrix progress\n")
