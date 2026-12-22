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
wb$close()
cat("PASS table contracts with inactive and active packs\n")
