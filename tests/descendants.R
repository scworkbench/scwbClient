library(scwbClient)
library(scworkbench)

path <- tempfile()
b <- wb_init_bundle(path)
ids <- paste0("a", seq_len(20))
wb_define_cells(b, ids, metadata = data.frame(cell_id = ids, group = rep(c("a","b"),10)))
wb_close_bundle(b)
w <- scwb_open(path)
v <- w$ops$core$metadata_cell_vector(source_column = "group", vector_name = "condition")$vector
stopifnot(!"descendants" %in% v$methods())
saved <- v$keep()
note <- w$decide("Use labels", "Preserve the labels.", list(condition = saved), "test")
d <- saved$descendants()
stopifnot(inherits(d, "scwb_descendants"), identical(d$key, saved$key),
  identical(d$capsules$capsule_id, note$capsule_id),
  nrow(d$steps)==0L, nrow(d$chronology)==0L, nrow(d$nodes)==1L, !nrow(d$edges),
  identical(names(d$steps), names(saved$ancestry()$steps)),
  all(names(scwb_schema("descendants")) %in% names(d)),
  any(grepl("No recorded downstream runs", capture.output(print(d)))),
  identical(v$descendants()$key, saved$key))
w$close()
stopifnot(inherits(try(saved$descendants(), silent=TRUE), "try-error"))
w <- scwb_open(path, read_only=TRUE)
stopifnot(identical(w$get(d$key)$descendants()$capsules, d$capsules))
w$close()

# The selected output fans out to two branches. A join also consumes
# a sibling output. Its other users and capsule relationships stay outside.
g <- list(nodes=data.frame(id=c("producer","x","y","a","b","other","p","q","join","z","cap","cap2"),
  node_type=c("run","artifact","artifact","run","run","run","artifact","artifact","run","artifact","capsule","capsule")),
  edges=data.frame(
    from=c("producer","producer","x","x","x","a","b","p","q","y","y","join","other","z","cap"),
    to=c("x","y","a","a","b","p","q","join","join","join","other","z","a","cap","cap2"),
    edge_type=c("MATERIALIZES","PRODUCES","CONSUMES","CONSUMES","CONSUMES","PRODUCES",
      "PRODUCES","CONSUMES","CONSUMES","CONSUMES","CONSUMES","PRODUCES","HAS_SNAPSHOT","CONSUMES","DERIVED_FROM")))
walk <- function(x) scwbClient:::.dependency_graph(x,"x","producer",TRUE)
d <- walk(g)
stopifnot(identical(d$nodes$id,c("x","a","b","p","q","join","z")),
          identical(d$capsules$to,"cap"), nrow(d$edges)==8L)
for (edge in list(c("z","a","CONSUMES"), c("other","p","PRODUCES"),
                  c("q","missing","CONSUMES"), c("other","x","PRODUCES"))) {
  bad <- g
  bad$edges[nrow(bad$edges)+1L,] <- edge
  stopifnot(inherits(try(walk(bad),silent=TRUE),"try-error"))
}
