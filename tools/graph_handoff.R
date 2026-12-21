library(scwbClient)
path <- tempfile()
b <- scworkbench::wb_init_bundle(path)
ids <- paste0("cell", 1:32)
invisible(scworkbench::wb_define_cells(b, ids))
set.seed(12)
z <- matrix(rnorm(32*4),32,dimnames=list(ids,NULL))
invisible(scworkbench::wb_add_space(b,"latent",z))
scworkbench::wb_close_bundle(b)
wb <- scwb_open(path, packs=c("scwbRepresentation","scwbNetworks"))
nn <- wb$ops$scwbrepresentation$knn_neighbors(space="latent",query_cells=ids,
  candidate_cells=ids,k=6L,include_query=TRUE,backend="rann_exact")
nets <- wb$ops$scwbnetworks
g <- nets$graph_from_neighbors(neighbors=nn$neighbors,k=5L,symmetrize="union",weighting="inverse_distance")
cl <- nets$graph_communities(source=g$result,weight_attribute="weight",resolution=1.2,iterations=2L,seed=4L)
labels <- nets$communities_to_cells(memberships=cl$memberships,space="latent")
stopifnot(inherits(try(wb$keys(g$result),silent=TRUE),"try-error"))
stopifnot(inherits(try(wb$data(g$result), silent=TRUE), "try-error"))
plan <- wb$plan_keep(graph=g$result, groups=labels$clusters)
stopifnot(nrow(wb$handoff()$staged) == nrow(plan))
extra <- plan$key[plan$output %in% c("memberships","communities","run_summary")]
stopifnot(length(extra)==3L, !any(plan$selected[plan$key %in% extra]))
warned <- FALSE
saved <- withCallingHandlers(wb$keep(graph=g$result,groups=labels$clusters,.include=extra),
  scwb_unselected_outputs=function(w) {
    stopifnot("neighbors" %in% w$omitted$output,!any(w$omitted$key %in% extra))
    warned <<- TRUE
    invokeRestart("muffleWarning")
  })
stopifnot(warned,all(extra %in% plan$key),all(c("memberships","communities","run_summary") %in% names(saved)))
keys <- wb$keys(saved)
wb$close()
wb <- scwb_open(path,read_only=TRUE)
x <- wb$reopen(keys)
h <- wb$handoff(c(keys, "not-a-key"))
stopifnot(all(head(h$required$status, -1) == "available"),
          tail(h$required$status, 1) == "missing or unresolved",
          "neighbors" %in% h$unresolved$output, nrow(h$staged) == 0L,
          !any(h$unresolved$output %in% c("memberships","communities","run_summary")))
stopifnot(identical(keys, wb$keys(x)), inherits(try(wb$edges(x$graph, 1L),silent=TRUE),"try-error"))
f <- tempfile(fileext=".tsv.gz")
wb$export(x$graph,f)
edges <- read.delim(f)
stopifnot(identical(wb$data(x$graph), wb$edges(x$graph)),
          identical(x$graph$edges(), wb$edges(x$graph)))
d <- as.matrix(dist(z))
stopifnot(nrow(edges)>0,all(edges$direction=="undirected"),
  max(abs(edges$distance-d[cbind(edges$source,edges$target)]))<1e-10,
  max(abs(edges$weight-1/(1+edges$distance)))<1e-10)
wb$close()
cat("PASS graph handoff\n")
