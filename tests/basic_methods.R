library(scwbClient)
methods_for <- getFromNamespace(".basic_methods", "scwbClient")
spec_for <- getFromNamespace(".basic_spec", "scwbClient")
for (kind in c("matrix", "space", "space_2d", "cell_vector", "feature_table", "obs_table")) {
  spec <- spec_for(kind)
  funcs <- methods_for(stop("Listing must not touch the client."), list(kind=kind))
  stopifnot(is.character(spec), all(nzchar(spec)), identical(names(funcs), names(spec)),
            !anyDuplicated(names(spec)), all(vapply(funcs, is.function, logical(1))))
}
stopifnot(!length(spec_for("graph")))
