library(scwbClient)
library(scworkbench)
packs <- c("scwbRepresentation","scwbLatent","scwbNetworks","scwbRNA",
           "scwbStatistics","scwbTrajectory","scwbATAC","scwbGenePrograms","scwbReferenceMap")
path <- tempfile()
b <- wb_init_bundle(path)
invisible(wb_define_cells(b,paste0("c",1:20)))
wb_close_bundle(b)
wb <- scwb_open(path, packs=packs, read_only=TRUE)
all_ops <- wb$search(include_deprecated = TRUE)
ops <- all_ops$operation
for (id in ops) {
  parts <- strsplit(id, "::", fixed=TRUE)[[1]]
  if (length(parts)==1L) parts <- c("core",parts)
  f <- wb$ops[[parts[1]]][[parts[2]]]
  stopifnot(is.function(f),!anyDuplicated(names(formals(f))))
}
print(wb)
adapters <- names(wb$import_adapters())
stopifnot(!length(intersect(ops, adapters)), !anyDuplicated(ops),
          setequal(c(ops, adapters), wb_list_ops()), length(ops) >= 97L)
wb$help("knn_neighbors")
wb$close()
cat("PASS",length(ops),"generated functions\n")
wb <- scwb_open(path,read_only=TRUE)
for(query in c("neighbour","marker genes","cluster cells","normalize RNA","chromatin accessibility")){
  matches <- wb$suggest(query=query,limit=3L)
  stopifnot(nrow(matches)>0L, all(matches$operation %in% wb$search(query)$operation))
  print(matches[,c("operation","missing_inputs")])
}
for (term in c("neighbour", "neighbors")) {
  first <- "scwbrepresentation::knn_neighbors"
  stopifnot(wb$search(term)$operation[1] == first,
            wb$suggest(query = term, limit = 1L)$operation[1] == first)
}
stopifnot(wb$search("graph_from_neighbors")$operation[1] == "scwbnetworks::graph_from_neighbors",
          "scwbstatistics::de_wilcox" %in% wb$search("marker genes")$operation,
          nrow(wb$suggest(limit=Inf)) == sum(!all_ops$deprecated))
old <- "scwbrepresentation::leiden"
if (old %in% all_ops$operation[all_ops$deprecated]) {
  stopifnot(!old %in% wb$search()$operation, !old %in% wb$suggest(limit=Inf)$operation,
            "scwbnetworks::graph_communities" %in% wb$search("cluster cells")$operation,
            is.function(wb$ops$scwbrepresentation$leiden))
}
wb$close()
cat("PASS ranked discovery across all packs\n")
