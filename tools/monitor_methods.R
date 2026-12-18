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
          nrow(wb$search(test="wilcoxon",fold_change="unknown_convention"))==0L,
          nrow(wb$search("unknown_not_real",test="wilcoxon"))==0L,
          inherits(try(wb$search("", "wilcoxon"),silent=TRUE),"try-error"),
          inherits(try(wb$search("",test=TRUE),silent=TRUE),"try-error"))
m <- wb$method("de_wilcox", format = "list", section = "definition")
stopifnot(identical(names(m),"definition"), nzchar(m$definition))
comparison <- wb$search(test="wilcoxon", fold_change="seurat_lognormalize",
                         adjustment_scope="all_features", explain=TRUE)
stopifnot(any(grepl("fold_change=", comparison$conflicts, fixed=TRUE)),
          any(nzchar(comparison$undeclared)))
if ("scwbstatistics::de_wilcox_seurat" %in% comparison$operation) {
  stopifnot(all(c("scwbstatistics::de_wilcox_seurat", "scwbstatistics::markers_wilcox_seurat")
    %in% comparison$operation[comparison$exact]))
}
example <- wb$example("peakvi_fit", format = "list")
stopifnot(grepl("scwbLatent", paste(deparse(example$setup),collapse=""), fixed=TRUE),
          grepl("wb$ops$scwblatent$peakvi_fit",deparse(example$call)[1],fixed=TRUE),
          length(example$script) > 0L, nrow(wb$staged()) == 0L)
stopifnot(is.null(wb$method("cell_set_derive",format="list")))
wb$close()
cat("PASS method discovery and live inspection\n")
