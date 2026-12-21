.require_plot <- function(ctx) {
  .open(ctx)
  if (!requireNamespace("ggplot2", quietly = TRUE))
    .abort("Install ggplot2 to draw plots. Discovery and execution do not require it.")
}

# Resolve an exact reference in the right bundle view. Identifiers supplied as
# strings always refer to the committed bundle, never to the newest run.
.source <- function(ctx, x, type) {
  if (.text(x)) return(list(view = ctx$b, id = x))
  r <- .resolve(ctx, x)
  if (!.accepts(type, r$kind)) .abort("Expected a ", type, " reference, got ", r$kind)
  if (r$state == "staged") {
    p <- .load(ctx, r)
    id <- if (type == "matrix") p$matrix_id else p$space_id
    if (!.text(id)) .abort("No staged ", type, " identifier for ", r$key)
    return(list(view = scworkbench::wb_session_view(ctx$s), id = id))
  }
  if (r$storage != type) .abort("No direct ", type, " binding for ", r$key)
  list(view = ctx$b, id = r$id)
}

.ids <- function(ids, label) {
  if (!is.character(ids) || !length(ids) || anyNA(ids) || any(!nzchar(ids)) || anyDuplicated(ids))
    .abort(label, " must be unique, nonempty character identifiers.")
  ids
}

.coords <- function(ctx, space, dims) {
  if (!is.numeric(dims) || length(dims) != 2L || !all(is.finite(dims)) ||
      any(dims < 1 | dims != floor(dims)) || anyDuplicated(dims))
    .abort("Choose two distinct positive integer dimensions.")
  dims <- as.integer(dims)
  src <- .source(ctx, space, "space")
  ids <- .ids(scworkbench::wb_cells_with_space(src$view, src$id, dims), "Space cells")
  # Wide two-dimensional getters always return x and y in native order.
  n <- scworkbench::wb_space_info(src$view, src$id)$dims
  z <- scworkbench::wb_space(src$view, src$id, cells = ids,
                              dims = if (n == 2L) NULL else sort(dims))
  if (is.data.frame(z)) {
    if (!identical(as.character(z$cell_id), ids)) .abort("Space cell order changed.")
    z <- as.matrix(z[, c("x", "y")])
  } else if (!identical(rownames(z), ids)) .abort("Space coordinates have no matching cell IDs.")
  if (ncol(z) != 2L || any(!is.finite(z))) .abort("Expected two finite coordinates per cell.")
  z <- z[, order(dims), drop = FALSE]
  list(id = src$id, data = data.frame(cell_id = ids, x = z[, 1L], y = z[, 2L], row.names = NULL))
}

.annotation <- function(ctx, x, ids) {
  if (.text(x)) {
    meta <- scworkbench::wb_meta(ctx$b, cols = unique(c("cell_id", x)))
    keys <- meta$cell_id
    values <- meta[[x]]
    label <- x
  } else {
    if (inherits(x, "scwb_outputs")) {
      refs <- lapply(as.list(x), function(r) .resolve(ctx, r))
      .abort("Choose metadata or a cell_vector output.",
             if (!any(vapply(refs, function(r) r$kind == "cell_vector", logical(1))))
               .conversion_hint(ctx, refs))
    }
    ref <- .resolve(ctx, x)
    if (ref$kind != "cell_vector")
      .abort("Choose metadata or a cell_vector output. Got ", ref$kind, ".",
             .conversion_hint(ctx, .named(list(ref), ref$output)))
    p <- .load(ctx, ref)
    keys <- p$cell_id
    values <- p$value
    if (identical(p$value_type, "categorical")) values <- as.factor(values)
    label <- ref$output
  }
  .ids(keys, "Annotation cells")
  if (length(keys) != length(values) || !is.atomic(values)) .abort("Invalid cell annotation.")
  values <- values[match(ids, keys)]
  if (all(is.na(values))) .abort("No annotated cells overlap this selection.")
  list(values = unname(values), label = label)
}

.features <- function(src, features, ids) {
  .ids(features, "Features")
  vals <- scworkbench::wb_matrix_read_features(src$view, src$id, features,
                                               cell_ids = ids, missing = "NA")
  if (!identical(rownames(vals), features) || !identical(colnames(vals), ids))
    .abort("Matrix axes do not match the requested features and cells.")
  absent <- rowSums(is.finite(vals)) == 0L
  if (any(absent)) .abort("No measured values for ", paste(features[absent], collapse = ", "))
  vals[!is.finite(vals)] <- NA_real_
  vals
}

.plot_theme <- function() {
  ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(panel.grid = ggplot2::element_blank(),
                   plot.title = ggplot2::element_text(face = "bold", colour = "#172F43"),
                   strip.text = ggplot2::element_text(face = "bold", colour = "#244962"),
                   axis.text = ggplot2::element_text(colour = "#455F70"),
                   plot.background = ggplot2::element_rect(fill = "white", colour = NA),
                   plot.caption = ggplot2::element_text(colour = "#526877", hjust = 0))
}

.map_plot <- function(ctx, space, color_by = NULL, matrix = NULL, features = NULL,
                      dims = c(1L, 2L), labels = FALSE, title = NULL,
                      point_size = 0.65, alpha = 0.8) {
  .require_plot(ctx)
  if (xor(is.null(matrix), is.null(features)) || (!is.null(features) && !is.null(color_by)))
    .abort("Choose color_by or supply both matrix and features.")
  xy <- .coords(ctx, space, dims)
  d <- xy$data
  n <- nrow(d)
  if (is.null(title)) title <- xy$id
  legend <- NULL
  if (!is.null(color_by)) {
    a <- .annotation(ctx, color_by, d$cell_id)
    d$value <- a$values
    legend <- a$label
  } else if (!is.null(features)) {
    src <- .source(ctx, matrix, "matrix")
    vals <- .features(src, features, d$cell_id)
    d <- d[rep(seq_len(n), times = length(features)), , drop = FALSE]
    d$value <- as.vector(t(vals))
    d$feature <- factor(rep(features, each = n), levels = features)
    legend <- src$id
  }
  if (labels && is.null(legend)) .abort("Group labels require color_by.")
  if (labels) d$value <- factor(d$value)
  missing <- sum(is.na(d$value))
  caption <- paste(format(n, big.mark = ","), "cells")
  if (missing) caption <- paste0(caption, "   /   ", missing, " missing values shown in grey")
  if (is.numeric(d$value)) d <- d[order(d$value, na.last = FALSE), , drop = FALSE]
  .data <- NULL
  plot <- ggplot2::ggplot(d, ggplot2::aes(x = .data$x, y = .data$y)) +
    ggplot2::coord_equal() + .plot_theme() +
    ggplot2::labs(title = title, caption = caption, colour = legend,
                  x = paste("Dimension", dims[1]), y = paste("Dimension", dims[2]))
  if (is.null(legend)) {
    plot <- plot + ggplot2::geom_point(size = point_size, alpha = alpha, colour = "#126D83")
  } else {
    plot <- plot + ggplot2::geom_point(ggplot2::aes(colour = .data$value),
                                        size = point_size, alpha = alpha)
    if (is.numeric(d$value)) {
      plot <- plot + ggplot2::scale_colour_viridis_c(option = "D", end = 0.95, na.value = "grey80")
    } else {
      plot <- plot + ggplot2::scale_colour_hue(c = 85, l = 53, na.value = "grey80") +
        ggplot2::guides(colour = ggplot2::guide_legend(override.aes = list(size = 3, alpha = 1)))
    }
  }
  if (labels) {
    # Place labels on observed cells near the coordinate-wise group median.
    groups <- split(seq_len(n), d$value, drop = TRUE)
    pos <- vapply(groups, function(i) {
      dx <- d$x[i] - stats::median(d$x[i])
      dy <- d$y[i] - stats::median(d$y[i])
      i[which.min(dx^2 + dy^2)]
    }, integer(1))
    plot <- plot + ggplot2::geom_label(data = d[pos, , drop = FALSE],
      ggplot2::aes(label = .data$value), size = 3, fontface = "bold", colour = "#172F43")
  }
  if (!is.null(features)) plot <- plot + ggplot2::facet_wrap(~feature)
  plot
}

.dot_plot <- function(ctx, matrix, features, group_by, cells = NULL, title = NULL) {
  .require_plot(ctx)
  src <- .source(ctx, matrix, "matrix")
  universe <- scworkbench::wb_cells(ctx$b, cell_set = "all")
  if (is.null(cells)) cells <- universe
  .ids(cells, "Cells")
  if (!all(cells %in% universe)) .abort("Unknown cell identifiers.")
  a <- .annotation(ctx, group_by, cells)
  groups <- split(seq_along(cells), a$values, drop = TRUE)
  v <- .features(src, features, cells)
  d <- do.call(rbind, lapply(names(groups), function(g) {
    block <- v[, groups[[g]], drop = FALSE]
    count <- rowSums(!is.na(block))
    data.frame(group = g, feature = features, measured = count, total = ncol(block),
      percent = ifelse(count > 0L, 100 * rowSums(block > 0, na.rm = TRUE) / count, NA_real_),
      mean = ifelse(count > 0L, rowMeans(block, na.rm = TRUE), NA_real_), row.names = NULL)
  }))
  d$feature <- factor(d$feature, levels = features)
  d$group <- factor(d$group, levels = rev(names(groups)))
  if (is.null(title)) title <- paste(src$id, "by", a$label)
  caption <- paste0("Positive = value > 0. Means use measured cells on the stored scale.",
                    "\n", sum(is.na(a$values)), " ungrouped cells excluded. ",
                    sum(d$total - d$measured), " missing measurements excluded.")
  .data <- NULL
  ggplot2::ggplot(d, ggplot2::aes(x = .data$feature, y = .data$group)) +
    ggplot2::geom_point(ggplot2::aes(colour = .data$mean, size = .data$percent), na.rm = TRUE) +
    ggplot2::geom_text(data = d[d$measured == 0, , drop = FALSE], label = "NA", size = 3) +
    ggplot2::scale_size_area(max_size = 8, limits = c(0, 100), breaks = c(25, 50, 75, 100)) +
    ggplot2::scale_colour_viridis_c(end = 0.88) + .plot_theme() +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1),
                   panel.grid.major = ggplot2::element_line(colour = "#EEF2F4")) +
    ggplot2::labs(title = title, x = NULL, y = NULL, size = "Positive (%)",
                  colour = "Mean", caption = caption)
}
