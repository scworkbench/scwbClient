library(scwbClient)
path <- tempfile()
ids <- paste0("c", 1:10)
b <- scworkbench::wb_init_bundle(path)
invisible(scworkbench::wb_define_cells(b, ids, metadata =
  data.frame(cell_id = ids, group = rep(c("a", "b"), 5L))))
scworkbench::wb_close_bundle(b)
wb <- scwb_open(path, progress = FALSE)
before <- globalCallingHandlers()
hint <- function() capture.output(getFromNamespace(".recovery_error", "scwbClient")(simpleError("test")), type = "message")
generate <- function(name) wb$ops$core$metadata_cell_vector(source_column = "group", vector_name = name)
wb$recovery()
wb$recovery()
stopifnot(!length(hint()), length(globalCallingHandlers()) == length(before) + 1L)
out <- generate("label")
stopifnot(length(hint()) == 1L, grepl("wb$staged()", hint(), fixed = TRUE))
saved <- wb$keep(out)
stopifnot(length(hint()) == 1L, grepl("wb$results()", hint(), fixed = TRUE),
          !grepl("staged", hint()))
other <- scwb_open(path, read_only = TRUE)
other$recovery()
stopifnot(length(hint()) == 1L)
other$close()
wb$recovery(FALSE)
stopifnot(!length(hint()))
wb$recovery()
invisible(generate("other_label"))
stopifnot(length(hint()) == 1L, grepl("staged", hint()), grepl("retained", hint()))
wb$close()
stopifnot(!length(hint()))

# Real top-level error, independent of any test harness handlers.
script <- tempfile(fileext = ".R")
writeLines(c(
  sprintf(".libPaths(%s)", paste(deparse(.libPaths()), collapse = " ")),
  'globalCallingHandlers(error = function(e) cat("other listener\\n", file = stderr()))',
  sprintf('wb <- scwbClient::scwb_open(%s, read_only = TRUE)', deparse(path)),
  'if (commandArgs(TRUE)[1] == "on") wb$recovery()',
  'invisible(tryCatch(stop("caught"), error = function(e) NULL))',
  'bad_input <- function() -"label"',
  'bad_input()'
), script)
for (mode in c("on", "off")) {
  result <- processx::run(file.path(R.home("bin"), "Rscript"),
    c("--vanilla", script, mode), error_on_status = FALSE)
  stopifnot(result$status != 0L, grepl("unary operator", result$stderr),
    grepl("bad_input", result$stderr), grepl("other listener", result$stderr),
    length(grep("[scworkbench]", strsplit(result$stderr, "\n")[[1]], fixed = TRUE)) ==
      as.integer(mode == "on"))
}
