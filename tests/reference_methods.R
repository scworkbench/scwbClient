library(scwbClient)
fixture <- function() {
  path <- tempfile("ref")
  b <- scworkbench::wb_init_bundle(path)
  invisible(scworkbench::wb_define_cells(b, ids, metadata = data.frame(cell_id = ids, group = values)))
  scworkbench::wb_close_bundle(b)
  path
}
ids <- paste0("cell", 1:20)
values <- rep(c("control", "treatment"), 10L)
path <- fixture()
wb <- scwb_open(path)
stopifnot(identical(wb$methods("graph"), scwb_methods("graph")))
other <- scwb_open(fixture())
reject <- function(expr) stopifnot(inherits(try(force(expr), silent = TRUE), "try-error"))
generate <- function(client) client$ops$core$metadata_cell_vector(source_column = "group", vector_name = "condition")
out <- generate(wb)
v <- out$vector
stopifnot(grepl("names(v)", v$describe()$example, fixed = TRUE),
          any(grepl("named vector", capture.output(print(v)), fixed = TRUE)))
stopifnot(all(c("data","preview","history","methods","describe","keep") %in% v$methods()),
          identical(v$data(), wb$data(v)), identical(v$preview(2), wb$preview(v, 2)),
          identical(v$describe(), wb$describe(v)), identical(v$history(), wb$history(v)))
reject(other$data(v))
reject(v$edges())
reject(v$dat())
read <- v$data
saved <- v$keep()
stopifnot(inherits(saved,"scwb_ref"), identical(saved$data(),read()),
          identical(v$describe()$state, "retained"), !"keep" %in% v$methods())
reject(saved$keep())
stopifnot("certificate" %in% saved$methods(), is.list(saved$certificate()),
          identical(saved$cells(),ids))
keys <- wb$keys(saved)
copy <- unserialize(serialize(saved, NULL))
reject(copy$data())
reject(wb$data(copy))
stopifnot(identical(copy$key, keys))
wb$close()
reject(read())
reject(saved$data())
stopifnot(identical(saved$key, keys))
wb <- scwb_open(path, read_only = TRUE)
reopened <- wb$reopen(keys)
stopifnot(identical(reopened$data(), stats::setNames(values, ids)), !"keep" %in% reopened$methods())
reject(saved$data())
wb$close()
group <- generate(other)
all_saved <- group$keep()
stopifnot(identical(names(all_saved), names(group)), identical(all_saved$vector$data(), group$vector$data()))
named <- other$reopen(c(keep = other$keys(all_saved$vector)))
stopifnot(identical(named$keep, named[["keep"]]))
other$close()
