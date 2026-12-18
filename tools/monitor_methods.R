# Integration check against core with live monitoring and the pilot pack metadata.
library(scwbClient)
path <- tempfile()
b <- scworkbench::wb_init_bundle(path)
invisible(scworkbench::wb_define_cells(b,paste0("c",1:12)))
scworkbench::wb_close_bundle(b)
wb <- scwb_open(path, packs=c("scwbStatistics","scwbRepresentation","scwbLatent"))
stopifnot(nrow(scwb_status(path))==0L, identical(wb$status(),scwb_status(path)),
  inherits(try(scwb_wait(path,timeout=0),silent=TRUE),"try-error"),
  !dir.exists(paste0(path,".sessions")))
for (op in c("de_wilcox","markers_topn","leiden","knn_neighbors","peakvi_fit")) {
  m <- wb$method(op,format="list")
  stopifnot(length(m$capabilities)>0L,nzchar(m$definition),nzchar(m$example),
            identical(m,wb$method(op)))
}
hits <- wb$search("differential expression",test="wilcoxon")
stopifnot(all(c("scwbstatistics::de_wilcox","scwbstatistics::markers_topn") %in% hits$operation),
          nrow(wb$search(test="wilcoxon",fold_change="seurat_lognormalize"))==0L,
          nrow(wb$search("unknown_not_real",test="wilcoxon"))==0L,
          inherits(try(wb$search("", "wilcoxon"),silent=TRUE),"try-error"),
          inherits(try(wb$search("",test=TRUE),silent=TRUE),"try-error"))
other <- setdiff(wb$search()$operation,
  c("scwbstatistics::de_wilcox","scwbstatistics::markers_topn",
    "scwbrepresentation::leiden","scwbrepresentation::knn_neighbors","scwblatent::peakvi_fit"))
stopifnot(is.null(wb$method(other[1],format="list")))
wb$close()
cat("PASS method discovery and live inspection\n")
