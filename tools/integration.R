library(scwbClient)
library(scworkbench)
root <- tempfile("client")
dir.create(root)
path <- file.path(root,"test.bundle")
b <- wb_init_bundle(path)
set.seed(37)
ids <- paste0("cell",1:80)
invisible(wb_define_cells(b,ids))
invisible(wb_attach_matrix(b,"rna",matrix(as.integer(rpois(40*80,4)),40,80,
    dimnames=list(paste0("G",1:40),ids)),feature_type="gene"))
wb_close_bundle(b)
wb <- scwb_open(path, packs=c("scwbRNA","scwbRepresentation"))
print(wb)
print(wb$search("pca"))
stopifnot(nrow(wb$staged())==0L)
rna <- wb$ops$scwbrna
ops <- wb$ops$scwbrepresentation
norm <- rna$matrix_log_normalize(matrix="rna", output_matrix_id="logrna")
fit <- ops$pca_fit(matrix=norm$matrix,n_components=5L,seed=1L)
print(fit)
map <- ops$umap_fit(space=fit$space,dims=1:5,n_neighbors=10L,seed=41L)
print(wb$staged())
cl <- ops$leiden(space=fit$space,k=10L,seed=4L,resolution=0.5)
reject <- function(expr, pattern) {
  msg <- tryCatch({force(expr); ""}, error=conditionMessage)
  stopifnot(grepl(pattern,msg,fixed=TRUE))
}
reject(wb$data(fit),"Select one result")
reject(wb$preview(fit$space,0),"preview size")
reject(wb$export(norm$matrix,tempfile(fileext=".csv")),"matrix handle")
stopifnot(identical(dim(wb$data(norm$matrix)), c(40L,80L)),
          identical(dim(wb$preview(norm$matrix,3)),c(3L,3L)))
stopifnot(is.data.frame(wb$data(fit$loadings)),
          identical(wb$describe(fit$space)$operation,"scwbrepresentation::pca_fit"),
          any(grepl("wb$data(",capture.output(print(fit)),fixed=TRUE)))
xy <- wb$data(map$space_2d)
latent <- wb$data(fit$space)
labels <- wb$data(cl$clusters)
stopifnot(identical(xy$cell_id,ids), identical(rownames(latent),ids),
          identical(names(labels),ids), identical(wb$describe(fit$space)$state,"staged"))
out <- tempfile(fileext=".tsv.gz")
wb$export(fit$space,out)
stopifnot(identical(read.delim(out)$cell_id,ids))
reject(wb$export(fit$space,out),"exists")
reject(wb$export(fit$space,file.path(path,"bad.csv")),"outside")
out <- tempfile(fileext=".csv")
wb$export(cl$clusters,out)
stopifnot(identical(read.csv(out)$cell_id,ids))
saved <- wb$keep(pca=fit$space,map=map$space_2d,clusters=cl$clusters,norm=norm$matrix)
stopifnot(identical(wb$describe(fit$space)$state,"retained"),
          identical(labels,wb$data(saved$clusters)),
          identical(dim(wb$data(saved$norm)),c(40L,80L)))
print(saved)
print(wb$receipt()[,c("output","status")])
stopifnot(identical(dim(wb$load(saved$pca)),c(80L,5L)))
coords <- wb$load(saved$map)
stopifnot(identical(coords$cell_id,ids),all(is.finite(coords$x)))
stopifnot(identical(wb$load(fit$space),wb$load(saved$pca)))
print(wb$results())
nn <- ops$knn_neighbors(space=saved$pca,query_cells="all",k=6L)
stopifnot(nrow(wb$load(nn$neighbors)$table)==480)
tbl <- wb$data(nn$neighbors)
# Verify distances against the source coordinates, independently of the search.
delta <- latent[tbl$query_cell_id,,drop=FALSE] - latent[tbl$cell_id,,drop=FALSE]
stopifnot(identical(names(nn), "neighbors"),
          identical(tbl$neighbor_rank,rep(seq_len(6L),length(ids))),
          isTRUE(all.equal(tbl$distance,unname(sqrt(rowSums(delta^2))))))
stopifnot(identical(tbl,wb$load(nn$neighbors)$table),
          identical(wb$preview(nn$neighbors),head(tbl)))
ws <- wb$summary()$workspace
wb$close()
wb <- scwb_open(path,resume=ws)
print(wb$staged())
tab <- wb$get(nn$neighbors$key)
saved2 <- wb$keep(tab)
wb$close()
wb <- scwb_open(path,read_only=TRUE)
stopifnot(nrow(wb$load(wb$get(saved2$key))$table)==480)
stopifnot(identical(coords,wb$load(wb$get(saved$map$key))))
reject(wb$data(saved$pca),"this client")
stopifnot(identical(tbl,wb$data(wb$get(saved2$key))),
          identical(wb$describe(wb$get(saved$pca$key))$operation,"scwbrepresentation::pca_fit"),
          identical(labels,wb$data(wb$get(saved$clusters$key))),
          identical(as.vector(latent),as.vector(wb$data(wb$get(saved$pca$key)))),
          identical(xy$cell_id,wb$data(wb$get(saved$map$key))$cell_id),
          identical(dim(wb$preview(wb$get(saved$norm$key))),c(6L,6L)))
wb$close()
cat("PASS integration\n")
