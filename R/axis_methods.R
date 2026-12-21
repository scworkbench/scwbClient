# Resolve the reference on every invocation, including after keep() or close().
# Never capture a loaded primitive or supply a bundle-wide fallback axis.
.axis_methods <- function(ctx, ref) {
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
    a <- scworkbench::wb_space_axis(b, id)
    if (which == "cells") return(a$cell_id)
    c(cells = length(a$cell_id), dimensions = a$n_dims)
  }
  if (ref$kind %in% c("matrix", "space", "space_2d")) {
    methods <- list(cells = function() axis("cells"), dimensions = function() axis("dimensions"))
    if (matrix) methods$features <- function() axis("features")
    return(methods)
  }
  if (ref$kind == "cell_vector")
    return(list(cells = function() .ids(.load(ctx, ref)$cell_id, "Result cells")))
  if (ref$kind %in% c("feature_table", "obs_table")) {
    methods <- list(columns = function() {
      x <- .resolve(ctx, ref)
      if (x$state == "retained")
        return(names(scworkbench::wb_art_table_slice(ctx$b, x$id, limit = 1L)))
      names(.load_resolved(ctx, x)$table)
    })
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
