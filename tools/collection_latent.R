library(scwbClient)
args <- commandArgs(TRUE)
fresh <- length(args) > 0
path <- if (fresh) args[1] else tempfile()
ids <- paste0("cell",1:48)
if (!fresh) {
  b <- scworkbench::wb_init_bundle(path)
  invisible(scworkbench::wb_define_cells(b,ids))
  set.seed(37)
  m <- matrix(rpois(40*48,4),40,dimnames=list(paste0("G",1:40),ids))
  invisible(scworkbench::wb_attach_matrix(b,"rna",m,feature_type="gene"))
  scworkbench::wb_close_bundle(b)
}
open <- function() scwb_open(path,packs="scwbRepresentation",progress=FALSE)
wb <- open()
ops <- wb$ops$scwbrepresentation
binding <- function(x) wb$history(x)$run$inputs$user_inputs
neighbors <- function(space) ops$knn_neighbors(space=space, query_cells=ids,
    candidate_cells=ids,k=6L,include_query=TRUE,backend="rann_exact")
project <- function(model,space,id="unused") ops$umap_transform(model=model,in_space=space,dims=1:5,space_id_out=id)
reject <- function(expr, expected) {
  before <- wb$staged()
  sessions <- wb$sessions()
  err <- tryCatch({force(expr);NULL},error=identity)
  if (inherits(err,"error")) message(conditionMessage(err))
  stopifnot(inherits(err,"error"), grepl(expected,conditionMessage(err),fixed=TRUE),
            identical(before,wb$staged()), nrow(wb$sessions())==nrow(sessions), !wb$summary()$paused)
  invisible(err)
}
if (!fresh) {
  fit <- ops$pca_fit(matrix="rna",n_components=5L,seed=1L)
  map <- ops$umap_fit(space=fit,dims=1:5,n_neighbors=10L,seed=41L)
  stopifnot(identical(binding(map$space_2d)$space$output,"space"))
} else {
  keys <- readRDS(paste0(path,".rds"))
  fit <- wb$reopen(keys$fit)
  map <- wb$reopen(keys$map)
  stopifnot(map$space_2d$kind=="space_2d",fit$space$kind=="space")
  twin <- wb$reopen(c(a=fit$space$key,b=fit$space$key))
  reject(neighbors(twin),"ambiguous")
  duplicate <- wb$reopen(c(a=map$model$key,b=map$model$key))
  reject(project(duplicate, fit),"ambiguous")
  other <- open()
  foreign <- other$reopen(keys$map)
  other$close()
  reject(project(foreign,fit),"this client")
}
reject(neighbors(map),"incompatible")
reject(project(fit,fit),"incompatible")
nn <- neighbors(fit)
nn2 <- neighbors(fit$space)
stopifnot(identical(binding(nn$neighbors),binding(nn2$neighbors)))
a <- ops$umap_transform(model=map,in_space=fit,dims=1:5)
b <- project(map$model,fit$space,"explicit.map")
stopifnot(identical(binding(a$space_2d)[c("model","in_space")],binding(b$space_2d)[c("model","in_space")]),
          identical(binding(a$space_2d)$model$output,"model"))
if (!fresh) {
  saved <- wb$keep(space=fit$space,space_2d=map$space_2d,model=map$model,.warn=FALSE)
  keys <- wb$keys(saved)
  saveRDS(list(fit=keys["space"],map=keys[c("model","space_2d")]),paste0(path,".rds"))
}
wb$close()
if(!fresh) stopifnot(system2(file.path(R.home("bin"),"Rscript"),
    c("--vanilla","tools/collection_latent.R",shQuote(path)))==0L)
cat("PASS latent collection selection",if(fresh) "reopened" else "staged","\n")
