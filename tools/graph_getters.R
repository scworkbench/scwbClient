library(scwbClient)
library(scworkbench)
path <- tempfile()
b <- wb_init_bundle(path)
ids <- paste0("node", 1:513)
graph <- wb_prim_graph(ids, "a", 1L, 2L, "undirected",
  edge_attributes = list(list(name = "weight", type = "float64", nullable = FALSE, values = 0.125)),
  graph_attributes = list(list(name = "identifier", type = "int64_decimal_string",
    nullable = FALSE, values = "9007199254740993")))
run <- wb_new_run("metadata_cell_vector", inputs = list(), params = list(), outputs = list(vector = graph))
invisible(wb_promote_analysis(b, setNames(list(run), run$run_id), head_run_id = run$run_id, outputs = "vector"))
wb_close_bundle(b)
wb <- scwb_open(path, read_only = TRUE)
g <- wb$get(wb$results()$key[[1L]])
stopifnot(setequal(g$methods(), subset(wb$methods("graph"), availability != "writable staged")$method),
  identical(g$nodes(), ids), !"cells" %in% g$methods(),
  identical(c(g$edges()$source, g$edges()$target), ids[1:2]), !nrow(g$bindings()$mappings),
  !length(g$bindings()$declarations))
a <- g$attributes()
stopifnot(identical(a$edge$weight, 0.125),
          identical(a$graph$identifier, "9007199254740993"))
wb$close()
stopifnot(inherits(try(g$nodes(), silent = TRUE), "try-error"))
cat("PASS retained graph getters\n")
