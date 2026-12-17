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
