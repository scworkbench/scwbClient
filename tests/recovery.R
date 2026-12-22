library(scwbClient)
path <- tempfile()
ids <- paste0("c", 1:10)
b <- scworkbench::wb_init_bundle(path)
invisible(scworkbench::wb_define_cells(b, ids, metadata =
  data.frame(cell_id = ids, group = rep(c("a", "b"), 5L))))
scworkbench::wb_close_bundle(b)
before <- globalCallingHandlers()
wrapped <- tryCatch(scwb_open(path, progress = FALSE), error = identity)
wrapped$close()
off <- scwb_open(path, recovery = FALSE)
off$close()
stopifnot(identical(globalCallingHandlers(), before))
wb <- scwb_open(path, progress = FALSE)
stopifnot(length(globalCallingHandlers()) == length(before) + 1L)
hint <- function() capture.output(getFromNamespace(".recovery_error", "scwbClient")(simpleError("test")), type = "message")
generate <- function(name) wb$ops$core$metadata_cell_vector(source_column = "group", vector_name = name)
wb$recovery()
wb$recovery()
stopifnot(!length(hint()), length(globalCallingHandlers()) == length(before) + 1L)
out <- generate("label")
stopifnot(length(hint()) == 1L, grepl("wb$staged()", hint(), fixed = TRUE))
notice <- capture.output(saved <- wb$keep(out), type = "message")
call <- sprintf('wb$get("%s")', saved$vector$key)
stopifnot(any(grepl(call, notice, fixed = TRUE)), any(grepl(call, hint(), fixed = TRUE)),
          any(grepl("metadata_cell_vector$vector", hint(), fixed = TRUE)))
stopifnot(any(grepl("wb$results()", hint(), fixed = TRUE)),
          !grepl("staged", hint()))
opening <- capture.output(other <- scwb_open(path, read_only = TRUE), type = "message")
stopifnot(any(grepl("10 cells, 1 artifact,", opening, fixed = TRUE)),
          any(grepl("wb$history()", opening, fixed = TRUE)))
other$recovery()
stopifnot(sum(grepl("[scworkbench]", hint(), fixed = TRUE)) == 1L)
other$close()
wb$recovery(FALSE)
stopifnot(!length(hint()))
wb$recovery()
invisible(generate("other_label"))
stopifnot(any(grepl("staged", hint())), any(grepl("retained", hint())))
wb$close()
stopifnot(!length(hint()))

# Real top-level error, independent of any test harness handlers.
script <- tempfile(fileext = ".R")
writeLines(c(
  sprintf(".libPaths(%s)", paste(deparse(.libPaths()), collapse = " ")),
  'globalCallingHandlers(error = function(e) cat("other listener\\n", file = stderr()))',
  'mode <- commandArgs(TRUE)[1]',
  'if (mode == "option") options(scwbClient.recovery = FALSE)',
  sprintf('wb <- if (mode == "off") scwbClient::scwb_open(%s, read_only = TRUE, recovery = FALSE) else scwbClient::scwb_open(%s, read_only = TRUE)', deparse(path), deparse(path)),
  sprintf('stopifnot(identical(%s$key, "%s"))', call, saved$vector$key),
  'invisible(tryCatch(stop("caught"), error = function(e) NULL))',
  'bad_input <- function() -"label"',
  'bad_input()'
), script)
for (mode in c("on", "off", "option")) {
  result <- processx::run(file.path(R.home("bin"), "Rscript"),
    c("--vanilla", script, mode), error_on_status = FALSE)
  stopifnot(result$status != 0L, grepl("unary operator", result$stderr),
    grepl("bad_input", result$stderr), grepl("other listener", result$stderr),
    length(grep("[scworkbench]", strsplit(result$stderr, "\n")[[1]], fixed = TRUE)) ==
      as.integer(mode == "on"))
}

silent <- capture.output({
  wb <- scwb_open(path, quiet = TRUE, progress = FALSE)
  result <- generate("quiet_label")
  saved <- wb$keep(result)
  stopifnot(!length(hint()))
  wb$close()
}, type = "message")
stopifnot(!length(silent))
