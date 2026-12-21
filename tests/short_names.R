library(scwbClient)
ops <- new.env(parent = emptyenv())
ops$a <- new.env(parent = emptyenv())
ops$b <- new.env(parent = emptyenv())
ops$a$shared <- ops$b$shared <- function(...) stop("must never execute")
ops$b$a <- function() 3
ops$a$only <- function(x) x
scwbClient:::.bind_short_names(ops)
stopifnot(identical(ops$only, ops$a$only), is.environment(ops$a), ops$b$a() == 3)
err <- tryCatch(ops$shared(x=stop("must never force")), error=identity)
stopifnot(inherits(err, "scwb_ambiguous_operation"),
          identical(err$candidates,c("a::shared","b::shared")))
path <- tempfile()
b <- scworkbench::wb_init_bundle(path)
scworkbench::wb_close_bundle(b)
wb <- scwb_open(path)
stopifnot(is.function(wb$ops$cell_set_derive),
          identical(wb$ops$cell_set_derive,wb$ops$core$cell_set_derive))
old <- wb$ops$cell_set_derive
wb$refresh()
stopifnot(grepl("Obsolete", tryCatch(old(), error=conditionMessage)))
wb$close()
