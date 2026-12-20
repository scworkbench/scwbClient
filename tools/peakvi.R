# Test only the newly fitted model in a private, disposable synthetic bundle.
library(scwbClient)
library(scworkbench)
gpu <- identical(Sys.getenv("TEST_GPU"), "1")
cat("GPU requested",gpu,"Python",Sys.getenv("SCWB_LATENT_PYTHON"),"\n")
set.seed(317)
path <- tempfile("peakvi-test")
b <- wb_init_bundle(path)
ref <- paste0("r",1:80)
query <- paste0("q",1:20)
invisible(wb_define_cells(b,c(ref,query)))
for (name in c("ref","query")) {
  ids <- if (name=="ref") ref else query
  m <- matrix(rpois(64*length(ids),0.7),64,dimnames=list(paste0("peak",1:64),ids))
  invisible(wb_attach_matrix(b,name,Matrix::Matrix(m,sparse=TRUE),feature_type="peak",cell_ids=ids))
}
wb_close_bundle(b)
wb <- scwb_open(path,packs=c("scwbLatent","scwbRepresentation"))
print(wb_operation_packs()[,c("namespace","version","backend")])
print(wb$search("peakvi"))
fit <- wb$ops$scwblatent$peakvi_fit(matrix="ref",n_latent=5L,n_layers=1L,n_hidden=16L,
                         max_epochs=2L,seed=311L,use_gpu=gpu,chunk_size=32L)
print(fit)
summary_table <- wb$data(fit$fit_summary)
stopifnot(is.data.frame(summary_table),identical(summary_table,wb$load(fit$fit_summary)$table),
          inherits(try(wb$data(fit$model), silent=TRUE), "try-error"),
          identical(wb$preview(fit$model),wb$describe(fit$model)))
out <- tempfile(fileext=".tsv")
wb$export(fit$fit_summary,out)
stopifnot(read.delim(out)$completed_epochs==2L)
saved <- wb$keep(fit$space, fit$model, fit$fit_summary)
print(saved)
wb$close()
wb <- scwb_open(path)
z <- wb$load(wb$get(saved$space$key))
stats <- wb$load(wb$get(saved$fit_summary$key))$table
stopifnot(identical(stats,wb$data(wb$get(saved$fit_summary$key))),identical(stats,summary_table))
print(stats[,intersect(names(stats),c("n_cells","n_features","completed_epochs","model_device","training_device_type","observed_latent_device","gpu_name"))])
stopifnot(identical(dim(z),c(80L,5L)),all(is.finite(z)),stats$completed_epochs==2L,
          stats$training_device_type==if(gpu)"cuda" else "cpu")
cat("PASS fit and recovery\n")
# This check uses only our own just-trained model, never a supplied model.
model <- wb$get(saved$model$key)
proj <- wb$ops$scwblatent$peakvi_project(model=model,query_matrix="query",
        space_id_out="query_latent",use_gpu=gpu,chunk_size=10L,
        pickle_execution_trust="operator_verified_source_v1")
retained <- wb$keep(proj$space,proj$projection_summary)
p <- wb$load(retained$space)
print(wb$load(retained$projection_summary)$table[,c("model_device","observed_latent_device")])
stopifnot(identical(dim(p),c(20L,5L)),all(is.finite(p)))
cat("PASS projection\n")
nn <- wb$ops$scwbrepresentation$knn_neighbors(space=wb$get(saved$space$key),query_cells=ref,candidate_cells=ref,
                                               k=6L,include_query=TRUE)
stopifnot(nrow(wb$load(nn$neighbors)$table)==480L)
wb$close()
cat("PASS PeakVI -> R neighbour search\n")
expected <- tempfile()
writeBin(as.double(t(rbind(z,p))),expected,size=8L,endian="little")
status <- system2(Sys.getenv("SCWB_LATENT_PYTHON"),c("tools/peakvi_read.py",path,
                  saved$space$id,retained$space$id,expected))
stopifnot(status==0L)
