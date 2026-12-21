# Rscript tools/graph_progress.R [path-to-rds]
# Optional input is a numeric latent matrix keyed by cell, or list(latent=...).
# Run in a private temporary directory with enough disk space for the graph.
library(scwbClient)
args <- commandArgs(TRUE)
if (length(args)) {
  x <- readRDS(args[1])
  latent <- if (is.matrix(x)) x else x$latent
} else {
  set.seed(12)
  latent <- matrix(rnorm(32 * 4), 32, dimnames=list(paste0("cell",1:32),NULL))
}
ids <- rownames(latent)
stopifnot(is.matrix(latent),is.numeric(latent),length(ids)>=21L,!anyDuplicated(ids))
path <- tempfile()
b <- scworkbench::wb_init_bundle(path)
invisible(scworkbench::wb_define_cells(b,ids))
invisible(scworkbench::wb_add_space(b,"latent",latent))
scworkbench::wb_close_bundle(b)
w <- scwb_open(path,packs=c("scwbRepresentation","scwbNetworks"),
               interval=if (length(args)) 15 else 1)
phases <- new.env(parent=emptyenv())
timed <- function(label, expr) {
  t <- system.time(value <- withCallingHandlers(expr, scwb_progress_units=function(e) {
    phases[[e$phase]] <- e$completed
  }))
  cat(label,nrow(latent),"cells",unname(t[["elapsed"]]),"seconds\n")
  value
}
n <- timed("neighbors",w$ops$scwbrepresentation$knn_neighbors(space="latent",
  query_cells=ids,candidate_cells=ids,k=21L,include_query=TRUE,backend="rann_exact"))
g <- timed("graph",w$ops$scwbnetworks$graph_from_neighbors(neighbors=n,k=20L,
  symmetrize="union",weighting="inverse_distance"))
saved <- timed("retain",w$keep(graph=g$result,.warn=FALSE))
stopifnot(is.character(saved$graph$key),
  all(c("staged graph edges","copied graph records","processed for retention") %in% ls(phases)))
w$close()
cat("PASS graph counters\n")
