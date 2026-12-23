library(scwbClient)
library(scworkbench)
path <- tempfile()
b <- wb_init_bundle(path)
ids <- paste0("a", seq_len(20))
wb_define_cells(b, ids, metadata = data.frame(cell_id = ids, group = rep(c("a","b"),10)))
wb_close_bundle(b)
w <- scwb_open(path)
create <- function(name) w$ops$core$metadata_cell_vector(source_column = "group", vector_name = name)$vector
other <- create("other")$keep()
v <- create("condition")
stopifnot(!"ancestry" %in% v$methods())
saved <- v$keep()
key <- saved$key
a <- saved$ancestry()
stopifnot(inherits(a, "scwb_ancestry"), identical(a$key,key), nrow(a$steps)==1L,
  identical(a$steps$run_id, saved$run), identical(a$steps$snapshot_id, saved$scope),
  key %in% a$steps$outputs[[1]], identical(a$steps$params[[1]],saved$history()$run$params),
  !other$run %in% a$steps$run_id, identical(v$ancestry()$key,key))
w$close()
stopifnot(inherits(try(saved$ancestry(), silent=TRUE),"try-error"))
w <- scwb_open(path, read_only=TRUE)
stopifnot(identical(w$get(key)$ancestry()$steps,a$steps))
w$close()
# A shared snapshot and an evidence-only branch must not expand the path.
graph <- list(nodes=data.frame(id=c("s","r","a","b","z","sibling","review"),
  node_type=c("source","run","artifact","run","artifact","run","capsule")),
  edges=data.frame(from=c("s","r","a","a","b","sibling","review"),
    to=c("r","a","b","b","z","b","z"),
    edge_type=c("CONSUMES","PRODUCES","CONSUMES","CONSUMES","PRODUCES","HAS_SNAPSHOT","EVIDENCE")))
walk <- function(x) scwbClient:::.ancestry_graph(x,"z","b")
stopifnot(identical(walk(graph)$nodes$id,c("s","r","a","b","z")),
          identical(walk(graph)$sources$id,"s"))
for (edge in list(c("a","r","CONSUMES"),c("sibling","z","PRODUCES"),c("unknown","a","CONSUMES"))) {
  g <- graph
  g$edges[nrow(g$edges)+1L,] <- edge
  stopifnot(inherits(try(walk(g),silent=TRUE),"try-error"))
}
