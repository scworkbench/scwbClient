library(scwbClient)
args <- commandArgs(TRUE)
fresh <- length(args) > 0
path <- if (fresh) args[1] else tempfile()
ids <- paste0("cell", 1:32)
if (!fresh) {
  b <- scworkbench::wb_init_bundle(path)
  invisible(scworkbench::wb_define_cells(b, ids))
  set.seed(12)
  z <- matrix(rnorm(32*4), 32, dimnames=list(ids, NULL))
  invisible(scworkbench::wb_add_space(b, "latent", z))
  scworkbench::wb_close_bundle(b)
}
open <- function() scwb_open(path, packs=c("scwbRepresentation","scwbNetworks"), progress=FALSE)
wb <- open()
nets <- wb$ops$scwbnetworks
graph <- nets$graph_from_neighbors
reject <- function(expr, pattern) {
  before <- wb$staged()
  sessions <- wb$sessions()
  err <- tryCatch({force(expr);NULL},error=identity)
  stopifnot(inherits(err,"error"), grepl(pattern,conditionMessage(err),fixed=TRUE),
            identical(before,wb$staged()), nrow(wb$sessions())==nrow(sessions), !wb$summary()$paused)
  err
}
if (!fresh) {
  nn <- wb$ops$scwbrepresentation$knn_neighbors(space="latent",query_cells=ids,
    candidate_cells=ids,k=6L,include_query=TRUE,backend="rann_exact")
} else {
  keys <- readRDS(paste0(path,".rds"))
  nn <- wb$reopen(keys)
  other <- open()
  foreign <- other$reopen(keys)
  other$close()
  invisible(reject(graph(neighbors=foreign), "this client"))
  duplicate <- wb$reopen(c(first=nn$neighbors$key,second=nn$neighbors$key))
  err <- reject(graph(neighbors=duplicate), 'neighbors = duplicate[["second"]]')
  stopifnot(inherits(err,"scwb_selection_error"), err$status=="ambiguous",
            identical(err$checks$candidate,c("first","second")))
}
invisible(reject(graph(neighbors=list(nn)), "single named"))
invisible(reject(graph(neighbors=nn,k=nn), "no automatic"))
infer <- graph(neighbors=nn,k=5L,symmetrize="union",weighting="inverse_distance")
explicit <- graph(neighbors=nn$neighbors,k=5L,symmetrize="union",weighting="inverse_distance")
binding <- function(x) wb$history(x)$run$inputs$user_inputs
a <- binding(infer$result)
b <- binding(explicit$result)
stopifnot(identical(a,b), !is.null(a$neighbors), identical(a$neighbors$output,"neighbors"))
if (!fresh) {
  cl <- nets$graph_communities(source=infer$result,weight_attribute="weight",resolution=1.2,iterations=2L,seed=4L)
  err <- reject(graph(neighbors=cl), "incompatible")
  stopifnot(err$status=="incompatible",nrow(err$checks)==3L,
            grepl("Requires knn_neighbors",conditionMessage(err),fixed=TRUE),
            grepl("distance (numeric)",conditionMessage(err),fixed=TRUE),
            !grepl("neighbors =",conditionMessage(err),fixed=TRUE))
  labels <- nets$communities_to_cells(memberships=cl,space="latent")
  stopifnot(identical(binding(labels$clusters)$memberships$output,"memberships"))
  saved <- wb$keep(neighbors=nn$neighbors, distance=nn$neighbor_distance,.warn=FALSE)
  saveRDS(wb$keys(saved),paste0(path,".rds"))
}
wb$close()
if(!fresh) stopifnot(system2(file.path(R.home("bin"),"Rscript"),
    c("--vanilla","tools/collection.R",shQuote(path)))==0L)
cat("PASS collection selection",if(fresh) "reopened" else "staged","\n")
