# The lower-level load() preserves core primitives. data() presents the same
# scientific value regardless of the reference's position in the lifecycle.
.result_format <- function(kind, fallback = "no data binding") {
  switch(kind,
    obs_table = , feature_table = "data frame",
    cell_vector = "named vector",
    cell_vector_family = "long table or key-by-cell matrix",
    space = "matrix (cells by dimensions), or data frame (cell_id, x, y) for 2D",
    space_2d = "data frame (cell_id, x, y)",
    matrix = "matrix handle (features by cells)",
    path_2d_family = "data frame (key, point, x, y)",
    space_path_family = "data frame (space_id, path_id, point, dim, value)",
    relation_family = "data frame (key, cell_id and recorded measures)",
    model_ref = "model input only",
    graph = "edge table after retention",
    fallback)
}

.data_hint <- function(x, arg) {
  method <- if (x$state == "unresolved") "history" else if (
    x$kind == "model_ref" || (x$kind == "graph" && x$state != "retained") ||
    is.null(.result_format(x$kind, NULL))) "describe" else "data"
  paste0("wb$", method, "(", arg, ")")
}

.family_table <- function(p) {
  cols <- switch(p$kind,
    path_2d_family = c("key", "point", "x", "y"),
    space_path_family = c("space_id", "path_id", "point", "dim", "value"),
    relation_family = c("key", "cell_id", Filter(function(k) !is.null(p[[k]]),
      c("weight", "value", "distance"))))
  values <- lapply(cols, function(k) p[[k]])
  if (!length(cols) || any(vapply(values, is.null, logical(1))) ||
      length(unique(lengths(values))) != 1L)
    .abort("Missing or unequal columns in ", p$kind, ". Inspect wb$load(ref).")
  as.data.frame(stats::setNames(values, cols), row.names = NULL, stringsAsFactors = FALSE)
}

# Examples are strings derived from the kind only. Neither display nor
# describe() should materialize the result to discover dimensions or columns.
.read_example <- function(x) {
  if (x$state == "unresolved") return("wb$history(ref)")
  switch(x$kind,
    cell_vector = "v <- ref$data(); head(v); head(names(v))",
    matrix = "ref$dimensions(); m <- wb$data(ref); m[1, 1, drop = FALSE]",
    space = , space_2d = "ref$dimensions(); xy <- ref$coordinates(); xy[, 1]",
    obs_table = , feature_table = "ref$columns(); ref$rows(limit = 6L)",
    .data_hint(x, "ref"))
}

.describe_result <- function(ctx, ref) {
  x <- .resolve(ctx, ref)
  list(key = x$key, operation = x$operation, output = x$output, kind = x$kind, state = x$state,
       format = .result_format(x$kind), example = .read_example(x))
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
  if (x$kind %in% c("path_2d_family", "space_path_family", "relation_family"))
    return(.family_table(.load_resolved(ctx, x)))
  if (x$kind == "graph") {
    if (x$state != "retained")
      .abort("Keep the graph first with saved <- wb$keep(graph = ref), then use wb$edges(saved$graph).")
    return(.edges(ctx, x))
  }
  if (x$kind == "model_ref")
    .abort("Models have no data table. Pass the reference directly to an operation or inspect wb$history(ref).")
  .abort("No data binding for ", x$kind, ". Inspect wb$describe(ref) and wb$load(ref).")
}

.preview_result <- function(ctx, ref, n) {
  if (!is.numeric(n) || length(n) != 1L || !is.finite(n) ||
      n < 1 || n > 100 || n != floor(n)) .abort("Choose a preview size from 1 to 100.")
  if (inherits(ref, "scwb_ref") && (ref$kind %in% c("model_ref", "graph") ||
      is.null(.result_format(ref$kind, NULL)))) return(.describe_result(ctx, ref))
  d <- .result_data(ctx, ref)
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
  d <- .result_data(ctx, x)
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
