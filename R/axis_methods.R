# Resolve the reference on every invocation, including after keep() or close().
# Never capture a loaded primitive or supply a bundle-wide fallback axis.
.basic_methods <- function(ctx, ref) {
  matrix <- identical(ref$kind, "matrix")
  axis <- function(which) {
    x <- .resolve(ctx, ref)
    id <- x$id
    b <- ctx$b
    if (x$state == "staged") {
      p <- .load_resolved(ctx, x)
      if (!is.null(p$values)) {
        if (which == "cells") return(p$cell_id)
        if (which == "features") return(p$feature_id)
        return(stats::setNames(as.integer(dim(p$values)), if (matrix)
          c("features", "cells") else c("cells", "dimensions")))
      }
      b <- scworkbench::wb_session_view(ctx$s)
      id <- if (matrix) p$matrix_id else p$space_id
      if (!.text(id)) .abort("Missing staged identifier. Inspect wb$history(ref).")
    } else if (x$storage != (if (matrix) "matrix" else "space")) {
      .abort("No direct axis binding. Inspect wb$history(ref).")
    }
    if (matrix) {
      if (which == "cells") return(scworkbench::wb_cells_with_matrix(b, id))
      if (which == "features") return(scworkbench::wb_feature_ids(b, id))
      info <- scworkbench::wb_matrix_info(b, id)
      return(c(features = as.integer(info$n_features), cells = as.integer(info$n_cells)))
    }
    a <- wb_space_axis(b, id)
    if (which == "cells") return(a$cell_id)
    c(cells = length(a$cell_id), dimensions = a$n_dims)
  }
  if (ref$kind %in% c("matrix", "space", "space_2d")) {
    methods <- list(cells = function() axis("cells"), dimensions = function() axis("dimensions"))
    if (matrix) {
      methods$features <- function() axis("features")
      methods$values <- function() .result_data(ctx, ref)
    } else {
      methods$coordinates <- function() {
        x <- .result_data(ctx, ref)
        if (is.matrix(x)) return(x)
        if (!is.data.frame(x) || !all(c("cell_id", "x", "y") %in% names(x)))
          .abort("Expected coordinates with canonical cell IDs.")
        out <- as.matrix(x[, c("x", "y"), drop = FALSE])
        rownames(out) <- .ids(x$cell_id, "Result cells")
        out
      }
    }
    return(methods)
  }
  metadata <- function() {
    m <- .load(ctx, ref)[["meta"]]
    if (is.null(m)) list() else m
  }
  if (ref$kind == "cell_vector")
    return(list(cells = function() .ids(.load(ctx, ref)$cell_id, "Result cells"),
                values = function() .result_data(ctx, ref),
                value_type = function() .load(ctx, ref)$value_type,
                metadata = metadata))
  if (ref$kind %in% c("feature_table", "obs_table")) {
    methods <- list(columns = function() {
      x <- .resolve(ctx, ref)
      if (x$state == "retained")
        return(names(scworkbench::wb_art_table_slice(ctx$b, x$id, limit = 1L)))
      names(.load_resolved(ctx, x)$table)
    })
    methods$rows <- function(limit = NULL) {
      if (is.null(limit)) return(.result_data(ctx, ref))
      if (!is.numeric(limit) || length(limit) != 1L || !is.finite(limit) ||
          limit < 1 || limit > .Machine$integer.max || limit != floor(limit))
        .abort("Choose a positive integer row limit.")
      x <- .resolve(ctx, ref)
      if (x$state == "retained")
        return(scworkbench::wb_art_table_slice(ctx$b, x$id, limit = as.integer(limit)))
      utils::head(.load_resolved(ctx, x)$table, as.integer(limit))
    }
    methods$dimensions <- function() stats::setNames(dim(.result_data(ctx, ref)), c("rows", "columns"))
    methods$metadata <- metadata
    declaration <- function(field) {
      x <- .resolve(ctx, ref)
      if (x$state == "retained")
        return(scworkbench::wb_art_table_info(ctx$b, x$id)[[field]][[1L]])
      .load_resolved(ctx, x)[[field]]
    }
    methods$table_type <- function() declaration("table_type")
    if (ref$kind == "obs_table")
      methods$entity_kind <- function() declaration("entity_kind")
    if (ref$kind == "feature_table") methods$features <- function() {
      # Rows can repeat a feature across contrasts. Preserve first appearance.
      tab <- .result_data(ctx, ref)
      ids <- tab[["feature_id"]]
      if (sum(names(tab) == "feature_id") != 1L || !is.character(ids) ||
          anyNA(ids) || !all(nzchar(ids)))
        .abort("No unambiguous feature_id text column. Inspect the table with $columns().")
      unique(ids)
    }
    return(methods)
  }
  list()
}

.basic_spec <- function(kind) {
  switch(kind,
    matrix = c(cells = "Cell IDs in matrix order.",
               dimensions = "Feature and cell counts.",
               features = "Feature IDs in matrix order.",
               values = "Feature-by-cell matrix or matrix handle without forced dense conversion."),
    space = , space_2d = c(cells = "Cell IDs in coordinate order.",
                           dimensions = "Cell and coordinate dimension counts.",
                           coordinates = "Coordinate matrix with cell IDs as row names."),
    cell_vector = c(cells = "Cell IDs in value order.",
                    values = "Values named by cell ID, preserving stored representation.",
                    value_type = "Declared semantic value type.",
                    metadata = "Recorded primitive metadata, or an empty list if absent."),
    feature_table = , obs_table = c(
      columns = "Column names in table order.",
      rows = "Table rows in order. Supply a positive integer limit for the first rows.",
      dimensions = "Row and column counts.",
      metadata = "Recorded primitive metadata, or an empty list if absent.",
      table_type = "Declared table specialization.",
      if (kind == "obs_table") c(entity_kind = "Declared observation entity kind.")
      else c(features = "Distinct IDs in first appearance order. Requires a canonical feature_id text column.")),
    stats::setNames(character(), character()))
}
