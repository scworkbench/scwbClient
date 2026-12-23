library(scwbClient)
path <- tempfile()
b <- scworkbench::wb_init_bundle(path)
scworkbench::wb_close_bundle(b)
wb <- scwb_open(path, packs = c("scwbLatent", "scwbRepresentation"))
before <- scworkbench::wb_operation_packs()
check_algorithms <- function() {
  for (q in names(terms)) stopifnot(terms[[q]] %in% wb$search(q)$operation)
}
terms <- c(FindVariableFeatures = "scwbrna::hvg_select",
           RunTFIDF = "scwbatac::matrix_tfidf",
           ruptures = "scwbtrajectory::trajectory_single_changepoint_regions")
check_algorithms()
stopifnot(!"scwbNetworks" %in% loadedNamespaces(), is.null(wb$ops$scwbnetworks))
print(system.time(hits <- wb$search("Leiden")))
print(hits)
id <- "scwbnetworks::graph_communities"
index <- match(id, hits$operation)
stopifnot(!is.na(index), !hits$active[index], hits$package[index] == "scwbNetworks",
          hits$activate[index] == 'wb$activate("scwbNetworks")',
          !id %in% wb$search("Leiden", scope="active")$operation,
          !id %in% wb$suggest(query="Leiden")$operation,
          id %in% wb$suggest(query="Leiden",scope="all")$operation)
silent <- capture.output(g <- wb$guide("graph_communities",format="list"))
shown <- capture.output(wb$guide(id,format="compact"))
stopifnot(!length(silent), !g$active, any(grepl(g$activate, shown, fixed=TRUE)),
          !is.null(g$example), identical(before,scworkbench::wb_operation_packs()),
          !"scwbNetworks" %in% loadedNamespaces(), is.null(wb$ops$scwbnetworks))
ops <- wb$search(include_deprecated=TRUE)
unloaded <- ops$operation[!ops$active]
guides <- lapply(unloaded, function(op) wb$guide(op,format="list"))
wb$activate(unique(ops$package[!ops$active]))
stopifnot(is.function(wb$ops$scwbnetworks$graph_communities),all(wb$search()$active))
for(i in seq_along(unloaded)) {
  a <- guides[[i]]
  b <- wb$guide(unloaded[i],format="list")
  stopifnot(b$active, identical(a$call_text,b$call_text),identical(a$parameters,b$parameters),
            identical(a$outputs,b$outputs), identical(a$interface$inputs,b$interface$inputs))
}
check_algorithms()
wb$close()
cat("PASS",length(unloaded),"inactive declarations and activation\n")
