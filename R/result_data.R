# The lower-level load() preserves core primitives. data() presents the same
# scientific value regardless of the reference's position in the lifecycle.
.result_format <- function(kind) {
  switch(kind,
    obs_table = , feature_table = "data frame",
    cell_vector = "named vector",
    cell_vector_family = "long table or key-by-cell matrix",
    space = , space_2d = "cells by dimensions (cell_id, x, y for 2D)",
    matrix = "matrix handle (features by cells)",
    model_ref = "model reference",
    graph = "graph reference (wb$edges after retention)",
    "reference")
}

.describe_result <- function(ctx, ref) {
  x <- .resolve(ctx, ref)
  list(key = x$key, operation = x$operation, output = x$output, kind = x$kind, state = x$state,
       format = .result_format(x$kind))
}

.result_data <- function(ctx, ref) {
  if (inherits(ref, "scwb_outputs"))
    .abort("Select one result, for example wb$data(fit$", names(ref)[1L], ").")
  x <- .resolve(ctx, ref)
  if (x$kind %in% c("matrix", "space", "space_2d")) {
    if (x$state == "staged") {
      p <- .load_resolved(ctx, x)
      if (!is.null(p$values)) {
        if (x$kind != "matrix" && ncol(p$values) == 2L)
          return(data.frame(cell_id = p$cell_id, x = p$values[, 1L], y = p$values[, 2L]))
        return(p$values)
      }
      view <- scworkbench::wb_session_view(ctx$s)
      id <- if (x$kind == "matrix") p$matrix_id else p$space_id
      if (!.text(id)) .abort("Missing staged identifier. Inspect wb$history(ref).")
      if (x$kind == "matrix") return(scworkbench::wb_matrix(view, id))
      return(scworkbench::wb_space(view, id))
    }
    if (x$storage %in% c("space", "matrix")) return(.load_resolved(ctx, x))
    .abort("This result has no direct binding. Inspect wb$history(ref) and wb$load(ref).")
  }
  if (x$kind %in% c("obs_table", "feature_table")) {
    table <- .load_resolved(ctx, x)$table
    if (!is.data.frame(table)) .abort("No in-memory table. Inspect wb$history(ref).")
    return(table)
  }
  if (x$kind == "cell_vector") {
    p <- .load_resolved(ctx, x)
    return(stats::setNames(p$value, .ids(p$cell_id, "Result cells")))
  }
  if (x$kind == "cell_vector_family") {
    p <- .load_resolved(ctx, x)
    if (is.matrix(p$value)) {
      d <- p$value
      dimnames(d) <- list(p$key, p$cell_id)
      return(d)
    }
    return(data.frame(key = p$key, cell_id = p$cell_id, value = p$value))
  }
  # Models and complex results stay opaque. Never deserialize a model here.
  x
}

.preview_result <- function(ctx, ref, n) {
  if (!is.numeric(n) || length(n) != 1L || !is.finite(n) ||
      n < 1 || n > 100 || n != floor(n)) .abort("Choose a preview size from 1 to 100.")
  d <- .result_data(ctx, ref)
  if (inherits(d, "scwb_ref")) return(.describe_result(ctx, d))
  if (ref$kind == "matrix" || (ref$kind == "cell_vector_family" && is.matrix(d))) {
    i <- seq_len(min(nrow(d), n))
    j <- seq_len(min(ncol(d), n))
    return(as.matrix(d[i, j, drop = FALSE]))
  }
  utils::head(d, n)
}

.export_result <- function(ctx, ref, path) {
  x <- .resolve(ctx, ref)
  if (!.text(path) || !grepl("\\.(csv|tsv)(\\.gz)?$", path))
    .abort("Use a .csv or .tsv path, optionally ending in .gz.")
  dest <- normalizePath(dirname(path.expand(path)), mustWork = TRUE)
  for (root in c(ctx$path, ctx$root)) {
    if (identical(dest, root) || startsWith(dest, paste0(root, "/")))
      .abort("Export outside the bundle and session workspaces.")
  }
  path <- file.path(dest, basename(path))
  if (file.exists(path) || .text(Sys.readlink(path))) .abort("Destination exists. Choose a new path.")
  if (x$kind == "matrix") .abort("Use wb$data(ref) to read a matrix handle and select a subset.")
  d <- if (x$kind == "graph") .edges(ctx, x) else .result_data(ctx, x)
  if (inherits(d, "scwb_ref")) .abort("Only flat results can be exported. Inspect wb$describe(ref).")
  if (x$kind == "cell_vector")
    d <- data.frame(cell_id = names(d), value = unname(d), stringsAsFactors = FALSE)
  if (is.matrix(d) && x$kind == "cell_vector_family")
    .abort("Use wb$data(ref) to select a subset of the key-by-cell matrix.")
  if (is.matrix(d)) {
    if ("cell_id" %in% colnames(d)) .abort("A dimension is already named cell_id.")
    d <- data.frame(cell_id = .ids(rownames(d), "Space cells"), d, check.names = FALSE)
  }
  if (!all(vapply(d, function(v) is.atomic(v) && is.null(dim(v)), logical(1))))
    .abort("Result has nested columns. Select flat columns with wb$data(ref) first.")
  tmp <- tempfile(".scwb-export-", tmpdir = dest)
  on.exit(unlink(tmp), add = TRUE)
  con <- if (endsWith(path, ".gz")) gzfile(tmp, "wt") else file(tmp, "wt")
  tryCatch(utils::write.table(d, file = con, row.names = FALSE, qmethod = "double",
           sep = if (grepl("\\.csv(\\.gz)?$", path)) "," else "\t"), finally = close(con))
  # A same-directory hard link publishes a completed file without replacing a
  # concurrent export. Fail closed on filesystems without hard-link support.
  if (!file.link(tmp, path)) .abort("Cannot publish export. Choose a new path on a filesystem supporting hard links.")
  invisible(path)
}
