library(scwbClient)
for (bad in list(NULL, NA_character_, "unknown", "../README", c("start", "import"))) {
  err <- tryCatch(scwb_help(bad), error = identity)
  stopifnot(inherits(err, "error"), grepl("Choose one help topic", conditionMessage(err)))
}
if (nzchar(system.file("onboarding", "START_HERE.md", package = "scworkbench"))) {
  text <- capture.output(entry <- scwb_help())
  stopifnot(basename(entry) == "START_HERE.md", any(grepl("scwb_help", text)))
  # Every route in the printed table must resolve to the linked file.
  routes <- grep("^\\| .*\\]\\(.*[.]md\\) \\| `", text, value = TRUE)
  stopifnot(length(routes) >= 10L)
  for (row in routes) {
    topic <- strsplit(row, "`", fixed = TRUE)[[1]][2]
    page <- capture.output(path <- scwb_help(topic))
    stopifnot(length(page) > 5L, grepl(paste0("(", basename(path), ")"), row, fixed = TRUE))
  }
  invisible(capture.output(index <- scwb_help("reference")))
  stopifnot(basename(index) == "README.md")
}

# Keep the operator vocabulary synchronized with the installed engine.
if (nzchar(system.file("onboarding", "PRIMITIVES.md", package = "scworkbench"))) {
  guide <- capture.output(scwb_help("primitives"))
  catalog <- scworkbench::wb_primitive_catalog_semantic()
  kinds <- vapply(catalog$primitives, function(x) x$primitive_kind, character(1))
  stopifnot(all(vapply(kinds, function(kind)
    sum(startsWith(guide, paste0("| `", kind, "` |"))) == 1L, logical(1))))
}
