library(scwbClient)
path <- tempfile()
b <- scworkbench::wb_init_bundle(path)
scworkbench::wb_close_bundle(b)
wb <- scwb_open(path, read_only=TRUE)
ops <- wb$search(include_deprecated=TRUE)
stopifnot(is.null(wb$guide("metadata_cell_vector", format="list")$walkthrough))
packs <- unique(ops$package[!ops$active])
covered <- character()
for (pack in packs) {
  folder <- system.file("scworkbench", "guides", package=pack)
  if (!nzchar(folder)) next
  for (file in list.files(folder, pattern="[.]md$")) {
    candidates <- ops$operation[ops$package %in% pack & endsWith(ops$operation, paste0("::", sub("[.]md$", "", file)))]
    stopifnot(length(candidates)==1L)
    g <- wb$guide(candidates, format="list")
    stopifnot(!g$active, identical(g$walkthrough, file.path(folder,file)))
    compact <- capture.output(wb$guide(candidates, format="compact"))
    stopifnot(any(grepl(g$walkthrough, compact, fixed=TRUE)))
    for (key in names(g$parameters)) {
      choices <- g$parameters[[key]]$choices
      if (length(choices)) {
        stopifnot(any(grepl(paste("Choices for", key), compact, fixed=TRUE)))
        for (value in choices) stopifnot(any(grepl(value, compact, fixed=TRUE)))
      }
    }
    tip <- grep("^> Tip: ", readLines(g$walkthrough, n=5L, warn=FALSE), value=TRUE)
    if (length(tip)) stopifnot(grepl(sub("^> Tip: ", "", tip[[1L]]),
      paste(trimws(compact), collapse=" "), fixed=TRUE))
    covered[candidates] <- g$walkthrough
  }
}
stopifnot(length(covered)>0L, !any(wb$search()$active & wb$search()$package %in% packs))
do.call(wb$activate, as.list(packs))
for (op in names(covered)) {
  g <- wb$guide(op,format="list")
  stopifnot(g$active, identical(g$walkthrough,covered[[op]]))
}
wb$close()
cat("PASS",length(covered),"installed walkthroughs before and after activation\n")
