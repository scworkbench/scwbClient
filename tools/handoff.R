# The parent retains only a temporary root. Children share no R objects.
args <- commandArgs(TRUE)
if (!length(args)) {
  root <- tempfile("handoff")
  dir.create(root)
  for (stage in c("start", "continue", "read")) {
    code <- system2(file.path(R.home("bin"), "Rscript"),
                    c("--vanilla","tools/handoff.R",stage,root))
    stopifnot(code == 0L)
  }
  cat("PASS independent three-process handoff\n")
  quit(save="no")
}
library(scwbClient)
path <- file.path(args[2],"map.bundle")
stage <- args[1]
cat("Stage",stage,"\n")
if (stage == "start") {
  b <- scworkbench::wb_init_bundle(path)
  set.seed(422)
  ids <- paste0("cell",1:80)
  invisible(scworkbench::wb_define_cells(b,ids))
  invisible(scworkbench::wb_attach_matrix(b,"counts",matrix(rpois(3200,5),40,80,
    dimnames=list(paste0("G",1:40),ids)),feature_type="gene"))
  scworkbench::wb_close_bundle(b)
  wb <- scwb_open(path, packs="scwbRepresentation")
  stopifnot("counts" %in% wb$inputs("pca_fit")$matrix$id)
  fit <- wb$ops$scwbrepresentation$pca_fit(matrix="counts",n_components=5L,seed=1L)
  stopifnot(fit$space$key %in% wb$inputs("knn_neighbors")$space$key)
  wb$close()
}
if (stage == "continue") {
  wb <- scwb_open(path,packs="scwbRepresentation")
  wb$resume(wb$sessions()$workspace)
  tab <- wb$staged()
  space <- wb$get(tab$key[tab$output=="space"])
  knn <- wb$ops$scwbrepresentation$knn_neighbors
  # Request more neighbors than available. Check error propagation and recovery.
  err <- tryCatch(knn(space=space,k=80L),error=identity)
  stopifnot(inherits(err,"scwb_client_error"),inherits(err$parent,"error"),
            grepl("Reduce k",conditionMessage(err)),wb$summary()$paused)
  wb$resume()
  nn <- knn(space=space,query_cells="all",k=6L)
  plan <- wb$plan_keep(space, nn$neighbors)
  # Exercise explicit sibling retention using the upstream PCA loadings.
  stopifnot(sum(plan$selected) == 2, any(plan$output == "loadings" & !plan$selected),
            !any(plan$output == "neighbor_distance"))
  saved <- wb$keep(space, nn$neighbors, .include = plan$key[plan$output == "loadings"])
  saveRDS(wb$keys(saved), file.path(args[2], "keys.rds"))
  stopifnot(saved$space$run %in% wb$history(saved$neighbors)$parents)
  wb$close()
}
if (stage == "read") {
  wb <- scwb_open(path,read_only=TRUE)
  saved <- wb$reopen(readRDS(file.path(args[2], "keys.rds")))
  x <- saved$space
  y <- saved$neighbors
  loadings <- wb$data(saved$loadings)
  stopifnot(saved$loadings$state == "retained",
            identical(loadings$feature_id, rep(paste0("G", 1:40), 5L)),
            identical(loadings$component, rep(1:5, each = 40L)),
            identical(wb$keys(x), x$key))
  stopifnot(identical(dim(wb$load(x)),c(80L,5L)),nrow(wb$load(y)$table)==480L)
  stopifnot(x$run %in% wb$history(y)$parents)
  print(wb)
  wb$close()
}
