# Inactive pack preview must distinguish two observation tables with different roles.
library(scwbClient)
library(scworkbench)
path <- tempfile()
b <- wb_init_bundle(path)
ids <- paste0("cell", 1:24)
invisible(wb_define_cells(b, ids))
set.seed(4)
invisible(wb_add_space(b, "latent", matrix(rnorm(72), 24, dimnames = list(ids, NULL))))
wb_close_bundle(b)
wb <- scwb_open(path, packs = "scwbRepresentation")
nn <- wb$ops$scwbrepresentation$knn_neighbors(space = "latent", k = 4L, backend = "rann_exact")
op <- "scwbnetworks::graph_from_neighbors"
stopifnot(!"scwbNetworks" %in% loadedNamespaces())
check <- function(x, active) {
  hit <- x$next_ops("graph_from_neighbors")
  i <- match(op, hit$operation)
  stopifnot(!is.na(i), hit$active[i] == active, hit$compatibility[i] == "compatible",
    hit$accepts[i] == "neighbors")
}
check(nn$neighbors, FALSE)
stopifnot(!"scwbNetworks" %in% loadedNamespaces())
wb$activate("scwbNetworks")
check(nn$neighbors, TRUE)
g <- wb$ops$scwbnetworks$graph_from_neighbors(neighbors = nn$neighbors, k = 3L)
part <- wb$ops$scwbnetworks$graph_communities(source = g$result,
  weight_attribute = "weight", seed = 4L, iterations = 2L, resolution = 1.2)
consumer <- "scwbnetworks::communities_to_cells"
stopifnot(part$memberships$kind == part$run_summary$kind,
          consumer %in% part$memberships$next_ops(scope = "active")$operation,
          !consumer %in% part$run_summary$next_ops(scope = "active")$operation,
          !consumer %in% wb$search(from = part$run_summary)$operation,
          inherits(try(wb$guide(consumer, from = part$run_summary), silent = TRUE), "try-error"))
saved <- wb$keep(memberships = part$memberships, .warn = FALSE)
saveRDS(wb$keys(saved$memberships), paste0(path, ".key"))
wb$close()
cat("PASS table contracts with inactive and active packs\n")

# A new process sees the retained memberships without the producer pack active.
if (nzchar(system.file("scworkbench", "operation-pack.json", package = "scwbTrajectory"))) {
  script <- tempfile(fileext = ".R")
  dput(quote({
    library(scwbClient)
    path <- commandArgs(TRUE)[1]
    wb <- scwb_open(path, packs = "scwbTrajectory")
    m <- wb$reopen(readRDS(paste0(path, ".key")))
    err <- tryCatch(wb$ops$scwbtrajectory$slingshot_fit(fit_space = "latent",
      clusters = m, model_id_out = "test"), error = conditionMessage)
    stopifnot(grepl('wb$activate("scwbNetworks")', err, fixed = TRUE),
              grepl("communities_to_cells", err, fixed = TRUE),
              !"scwbNetworks" %in% loadedNamespaces(), !nrow(wb$staged()))
    wb$close()
  }), script)
  stopifnot(system2(file.path(R.home("bin"), "Rscript"), shQuote(c(script, path))) == 0L)
  cat("PASS explicit conversion hint for an inactive pack\n")
}
