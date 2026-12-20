library(scwbClient)
library(scworkbench)
set.seed(12)
path <- tempfile()
b <- wb_init_bundle(path)
ids <- paste0("cell", seq_len(120L))
group <- rep(c("root", "left", "right"), each = 40L)
coords <- cbind(rep(c(0,-2,2),each=40L), rep(c(0,2,2),each=40L), rep(c(0,-1,1),each=40L)) +
  matrix(rnorm(360, sd=0.1),120)
rownames(coords) <- ids
invisible(wb_define_cells(b,ids))
invisible(wb_add_space(b,"fit",coords))
invisible(wb_add_space(b,"plot",coords[,1:2]))
invisible(wb_attach_metadata(b,data.frame(cell_id=ids, cluster=group)))
wb_close_bundle(b)
wb <- scwb_open(path,packs="scwbTrajectory")
clusters <- wb$ops$core$metadata_cell_vector(source_column="cluster",
  vector_name="groups",value_type="categorical",min_cells=1L)$vector
fit <- wb$ops$scwbtrajectory$slingshot_fit(fit_space="fit",clusters=clusters,
  start.clus="root",model_id_out="test_fit",min_cells=1L)
check_model <- function(x) {
  msg <- tryCatch(wb$data(x),error=conditionMessage)
  stopifnot(is.character(msg), grepl("Models have no data table", msg),
    identical(wb$preview(x),wb$describe(x)))
}
check_model(fit$model)
pr <- wb$ops$scwbtrajectory$slingshot_project(model=fit$model,plot_space="plot",approx_points=40L)
d <- wb$data(pr$curves)
stopifnot(is.data.frame(d),identical(names(d),c("key","point","x","y")),
          length(unique(d$key))==2L, all(table(d$key)==40L),
          identical(wb$preview(pr$curves),head(d)))
saved <- wb$keep(curves=pr$curves,model=fit$model,pseudotime=fit$pseudotime,weights=fit$lineage_weights)
stopifnot(identical(d,wb$data(saved$curves)))
keys <- wb$keys(saved)
wb$close()
wb <- scwb_open(path,read_only=TRUE)
x <- wb$reopen(keys)
check_model(x$model)
stopifnot(identical(d,wb$data(x$curves)))
f <- tempfile(fileext=".tsv")
wb$export(x$curves,f)
stopifnot(isTRUE(all.equal(d,read.delim(f),tolerance=1e-12)))
wb$close()
cat("PASS projected curves\n")
