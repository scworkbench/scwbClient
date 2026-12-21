library(scwbClient)
path <- tempfile()
b <- scworkbench::wb_init_bundle(path)
set.seed(422)
ids <- paste0("cell", 1:80)
genes <- paste0("G", 1:40)
invisible(scworkbench::wb_define_cells(b, ids, metadata = data.frame(
  cell_id = ids, group = rep(c("a","b"), each = 40L))))
invisible(scworkbench::wb_attach_matrix(b, "counts", matrix(rpois(3200,5),40,80,
  dimnames = list(genes,ids)), feature_type = "gene"))
scworkbench::wb_close_bundle(b)
packs <- c("scwbRepresentation","scwbRNA","scwbStatistics")
wb <- scwb_open(path, packs = packs)
g <- wb$ops$core$metadata_cell_vector(source_column = "group", vector_name = "condition")
norm <- wb$ops$scwbrna$matrix_log_normalize(matrix = "counts",output_matrix_id = "logcounts")
fit <- wb$ops$scwbrepresentation$pca_fit(matrix = "counts",n_components = 5L,seed = 1L)
de <- wb$ops$scwbstatistics$markers_wilcox_seurat(matrix = norm$matrix, clusters = g$vector)
check <- function(space, matrix, vector, markers, summary) {
  stopifnot(identical(summary$entity_kind(), "matrix"),
            identical(summary$table_type(), "matrix_log_normalize_summary"),
            identical(summary$columns(), names(summary$rows())))
  stopifnot(identical(space$coordinates(), space$data()),
            identical(dim(matrix$values()), dim(matrix$data())),
            identical(vector$values(), vector$data()), is.list(vector$metadata()),
            identical(vector$value_type(), wb$load(vector)$value_type),
            identical(markers$table_type(), "markers_wilcox_seurat"),
            identical(markers$metadata(), wb$load(markers)$meta),
            identical(markers$rows(), markers$data()),
            identical(unname(markers$dimensions()), dim(markers$data())),
            isTRUE(all.equal(markers$rows(limit=2L), head(markers$data(), 2L), check.attributes=FALSE)),
            inherits(try(markers$rows(limit=0),silent=TRUE),"try-error"))
  stopifnot(identical(space$cells(), ids), identical(matrix$cells(), ids),
            identical(vector$cells(), ids), identical(matrix$features(), genes),
            identical(space$dimensions(), c(cells=80L,dimensions=5L)),
            identical(matrix$dimensions(), c(features=40L,cells=80L)),
            identical(markers$features(), unique(markers$data()$feature_id)),
            identical(markers$columns(), names(markers$data())),
            !"cells" %in% markers$methods(), !"features" %in% space$methods())
}
check(fit$space,norm$matrix,g$vector,de$markers,norm$summary)
saved <- wb$keep(space=fit$space,matrix=norm$matrix,vector=g$vector,markers=de$markers,summary=norm$summary)
check(fit$space,norm$matrix,g$vector,de$markers,norm$summary)
keys <- wb$keys(saved)
wb$close()
wb <- scwb_open(path,packs=packs,read_only=TRUE)
r <- wb$reopen(keys)
check(r$space,r$matrix,r$vector,r$markers,r$summary)
wb$close()
cat("PASS staged, promoted and reopened result axes\n")
