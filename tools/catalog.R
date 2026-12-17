library(scwbClient)
library(scworkbench)
packs <- c("scwbRepresentation","scwbLatent","scwbNetworks","scwbRNA",
           "scwbStatistics","scwbTrajectory","scwbATAC","scwbGenePrograms","scwbReferenceMap")
path <- tempfile()
b <- wb_init_bundle(path)
invisible(wb_define_cells(b,paste0("c",1:20)))
wb_close_bundle(b)
wb <- scwb_open(path, packs=packs, read_only=TRUE)
ops <- wb$search()$operation
for (id in ops) {
  parts <- strsplit(id, "::", fixed=TRUE)[[1]]
  if (length(parts)==1L) parts <- c("core",parts)
  f <- wb$ops[[parts[1]]][[parts[2]]]
  stopifnot(is.function(f),!anyDuplicated(names(formals(f))))
}
print(wb)
stopifnot(length(ops)==length(wb_list_ops()),length(ops)>=97L)
wb$help("knn_neighbors")
wb$close()
cat("PASS",length(ops),"generated functions\n")
wb <- scwb_open(path,read_only=TRUE)
for(query in c("neighbour","marker genes","cluster cells","normalize RNA","chromatin accessibility")){
  matches <- wb$suggest(query=query,limit=3L)
  stopifnot(nrow(matches)>0L, all(matches$operation %in% wb$search(query)$operation))
  print(matches[,c("operation","missing_inputs")])
}
stopifnot(wb$search("neighbour")$operation[1]=="scwbrepresentation::knn_neighbors",
          wb$search("cluster cells")$operation[1]=="scwbrepresentation::leiden",
          "scwbstatistics::de_wilcox" %in% wb$search("marker genes")$operation,
          nrow(wb$suggest(limit=Inf))==length(ops))
wb$close()
cat("PASS ranked discovery across all packs\n")
