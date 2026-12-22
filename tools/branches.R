library(scwbClient)
library(scworkbench)
reject <- function(expr, pattern) {
  msg <- tryCatch({force(expr); ""},error=conditionMessage)
  stopifnot(grepl(pattern,msg,fixed=TRUE))
}
set.seed(28)
path <- tempfile()
b <- wb_init_bundle(path)
ids <- paste0("c",1:80)
invisible(wb_define_cells(b,ids))
invisible(wb_attach_matrix(b,"rna",matrix(rpois(40*80,4),40,80,
    dimnames=list(paste0("G",1:40),ids)),feature_type="gene"))
wb_close_bundle(b)
wb <- scwb_open(path,packs="scwbRepresentation")
pca <- wb$ops$scwbrepresentation$pca_fit
first <- pca(matrix="rna",n_components=5L,space_id_out="first",seed=4L)
second <- pca(matrix="rna",n_components=4L,space_id_out="second",seed=4L)
reject(first$spa,"exact output")
stopifnot(identical(lapply(first, function(x) x$key), lapply(unclass(first), function(x) x$key)),
          "scwbrepresentation::umap_fit" %in% wb$search(from = first$space, produces = "space_2d")$operation,
          nrow(wb$overview()$staged) == nrow(wb$staged()))
reject(wb$keep(first$space,first$space),"Repeated")
reject(wb$ops$scwbrepresentation$knn_neighbors(space=list(first),query_cells="all"),"single named")
stopifnot(!wb$summary()$paused)
saved <- wb$keep(primary=first$space)
stopifnot(identical(lapply(saved, function(x) x$key), list(primary = saved$primary$key)),
          saved$primary$key %in% wb$overview()$retained$key)
reject(wb$load(second$space),"not retained")
stopifnot(identical(saved$primary$id,"first"), !second$space$run %in% wb$history()$run_id)
wb$close()
wb <- scwb_open(path)
reject(wb$load(saved$primary),"this client")
reject(wb$ops$scwbrepresentation$knn_neighbors(space=saved$primary,query_cells="all"),"this client")
stopifnot(is.null(wb$summary()$workspace))
x <- wb$get(saved$primary$key)
stopifnot(identical(dim(wb$load(x)), c(80L,5L)))
fit <- wb$ops$scwbrepresentation$pca_fit(matrix="rna",n_components=3L,space_id_out="third",seed=4L)
stopifnot(length(fit) > 1L, all(wb$plan_keep(fit)$selected))
kept <- wb$keep(fit)
stopifnot(identical(names(kept), names(fit)),
          all(vapply(kept, function(ref) identical(ref$state, "retained"), logical(1))),
          identical(dim(wb$load(kept$space)), c(80L,3L)))
wb$close()
cat("PASS selective branch retention, duplicate selectors, exact names and client ownership\n")
