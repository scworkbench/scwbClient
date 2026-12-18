# Optional documentation is data only. Keep the core interface and execution
# contract unchanged even when a pack supplies a richer teaching example.
.example_index <- function(registry, specs) {
  result <- list()
  for (i in seq_len(nrow(registry))) {
    package <- as.character(registry$package[i])
    path <- system.file("scworkbench", "examples.tsv", package = package)
    if (!nzchar(path)) next
    guide <- tryCatch(utils::read.delim(path, colClasses = "character", quote = "",
                                        na.strings = character()), error = function(e) NULL)
    if (!identical(names(guide), c("operation", "file", "arguments"))) next
    for (j in seq_len(nrow(guide))) {
      id <- guide$operation[j]
      file <- guide$file[j]
      if (!startsWith(id, paste0(registry$namespace[i], "::")) ||
          is.null(specs[[id]]) || !grepl("^[A-Za-z0-9_-]+[.]R$", file)) next
      script <- system.file("examples", file, package = package)
      if (!nzchar(script)) next
      keys <- if (guide$arguments[j] == "-") character() else
        strsplit(guide$arguments[j], ",", fixed = TRUE)[[1L]]
      if (anyDuplicated(keys) || !all(keys %in% .schema(specs[[id]]))) next
      result[[id]] <- list(path = script, arguments = keys)
    }
  }
  result
}

# Show the public template and the teaching script without evaluating either.
.example <- function(ctx, operation, from, format) {
  g <- .guide(ctx, operation, from, display = FALSE)
  spec <- g$interface
  ns <- strsplit(spec$op_name, "::", fixed = TRUE)[[1]]
  pack <- if (length(ns) == 1L) character() else
    ctx$registry$package[ctx$registry$namespace == ns[1L]]
  setup <- substitute(wb <- scwbClient::scwb_open("example.bundle", packs = pack))
  path <- g$example$path
  script <- if (!is.null(path)) readLines(path, encoding = "UTF-8", warn = FALSE)
  example <- list(setup = setup, call = g$call, path = path, script = script)
  if (format == "list") return(example)
  if (.deprecated_op(spec))
    cat("Deprecated. Replacement ", spec$method$capabilities$replacement, "\n", sep = "")
  if (length(pack)) cat("Activate the pack when opening an existing bundle.\n")
  cat("Call through the client. Replace the path and choose_* placeholders.\n",
      paste(deparse(setup), collapse = "\n"), "\n",
      paste(deparse(g$call), collapse = "\n"), "\n", sep = "")
  if (length(script)) {
    cat("Separate installed teaching script at ", path, "\n", sep = "")
    cat(script, sep = "\n")
  } else cat("No installed teaching script for this operation.\n")
  invisible(example)
}
