# Method discovery uses the kind alone. Payload access stays inside the call.
.family_spec <- function(kind) {
  meta <- c(metadata = "Primitive metadata as recorded")
  keys <- c(keys = "Distinct family keys in first appearance order")
  cells <- c(cells = "Distinct represented cell IDs in first appearance order")
  switch(kind,
    cell_vector_family = c(keys, cells,
      values = "Scores in row order or a named key-by-cell matrix",
      value_type = "Declared family value type", meta),
    relation_family = c(keys, cells,
      values = "Row values, or NULL if absent",
      weights = "Row weights, or NULL if absent",
      distances = "Row distances, or NULL if absent", meta),
    path_2d_family = c(keys,
      points = "Path rows with key, point index, x and y", meta),
    space_path_family = c(
      space_ids = "Distinct space IDs in first appearance order",
      path_ids = "Distinct path labels, possibly shared between spaces",
      paths = "Distinct space and path ID pairs in first appearance order",
      points = "Coordinate rows with space, path, point index, dimension and value",
      values = "Coordinate values in row order", meta),
    model_ref = c(metadata = "Pack descriptors, or an empty list",
      cells = "Ordered fitted cell IDs from core, or NULL if unavailable",
      source_ref = "Registered model capture ID and checksum, or NULL",
      engine = "Recorded model engine",
      model_space_id = "Model space ID as recorded, possibly empty",
      in_space_id = "Input space ID as recorded, possibly empty",
      inputs = "Producer run input record from history, not training data",
      parameters = "Producer run parameters from history, not fitted weights"),
    character())
}

.family_field <- function(p, method) {
  if (identical(p[["kind"]], "model_ref")) {
    if (method == "metadata" && is.null(p[["meta"]])) return(list())
    if (method == "cells") return(p[["fitted_cell_ids"]])
    if (method == "source_ref") return(p[["model_source_ref"]])
  }
  switch(method,
    metadata = p[["meta"]],
    keys = unique(p[["key"]]),
    cells = unique(p[["cell_id"]]),
    values = {
      x <- p[["value"]]
      if (is.matrix(x)) dimnames(x) <- list(p[["key"]], p[["cell_id"]])
      x
    },
    weights = p[["weight"]],
    distances = p[["distance"]],
    space_ids = unique(p[["space_id"]]),
    path_ids = unique(p[["path_id"]]),
    paths = {
      ids <- unique(data.frame(space_id = p[["space_id"]], path_id = p[["path_id"]],
                               stringsAsFactors = FALSE))
      rownames(ids) <- NULL
      ids
    },
    points = .family_table(p),
    p[[method]])
}

.family_methods <- function(ctx, ref) {
  methods <- names(.family_spec(ref$kind))
  .named(lapply(methods, function(method) {
    force(method)
    function() {
      if (method %in% c("inputs", "parameters")) {
        run <- .history(ctx, .resolve(ctx, ref))$run
        return(if (method == "inputs") run$inputs else run$params)
      }
      .family_field(.load(ctx, ref), method)
    }
  }), methods)
}
