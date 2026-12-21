library(scwbClient)
library(scworkbench)
path <- tempfile()
b <- wb_init_bundle(path)
ids <- paste0("node", 1:513)
graph <- wb_prim_graph(lapply(ids, function(id) list(node_id = id)),
  list(list(edge_id = "a", kind = "ordinary", direction = "undirected")),
  lapply(1:2, function(i) list(incidence_id = paste0("i", i), edge_id = "a",
    node_id = ids[i], role = "member", ordinal = i - 1)),
  edge_attributes = list(list(name = "weight", type = "float64_le_hex", nullable = FALSE,
    values = wb_graph_encode_finite_f64(0.125))),
  incidence_attributes = list(list(name = "present", type = "bool", nullable = TRUE,
    values = list(TRUE, NULL))),
  graph_attributes = list(list(name = "identifier", type = "int64_decimal_string",
    nullable = FALSE, values = list("9007199254740993"))))
run <- wb_new_run("metadata_cell_vector", inputs = list(), params = list(), outputs = list(vector = graph))
invisible(wb_promote_analysis(b, setNames(list(run), run$run_id), head_run_id = run$run_id, outputs = "vector"))
wb_close_bundle(b)
wb <- scwb_open(path, read_only = TRUE)
ref <- wb$get(wb$results()$key[[1L]])
g <- scwbClient:::.graph_methods(environment(wb$edges)$ctx, ref)
stopifnot(identical(names(g), names(scwbClient:::.graph_spec("graph"))),
  identical(g$nodes(), ids), !"cells" %in% names(g),
  identical(g$incidences()$node_id, ids[1:2]), !nrow(g$bindings()$mappings),
  !length(g$bindings()$declarations))
a <- g$attributes()
stopifnot(identical(a$edge$weight, 0.125), identical(a$incidence$present, c(TRUE, NA)),
          identical(a$graph$identifier, "9007199254740993"))
wb$close()
stopifnot(inherits(try(g$nodes(), silent = TRUE), "try-error"))
cat("PASS retained graph getters\n")
