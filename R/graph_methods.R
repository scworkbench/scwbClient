.graph_spec <- function(kind) {
  if (!identical(kind, "graph")) return(character())
  c(nodes = "Retained node IDs in graph order, including isolates.",
    incidences = "Retained edge memberships, roles and endpoint ordinals, including hyperedges.",
    attributes = "Retained attribute tables by scope in entity order. Int64 values remain exact decimal strings.",
    bindings = "Retained axis declarations, node mappings and source verification status.")
}

# Each call rechecks the reference and the retained graph. Only fetch the
# requested components. A byte-limited page may contain fewer than 512 rows.
.graph_methods <- function(ctx, ref) {
  reader <- function() {
    x <- .resolve(ctx, ref)
    if (x$kind != "graph" || x$state != "retained") .abort("Supply a retained graph.")
    info <- scworkbench::wb_art_graph_info(ctx$b, x$id)
    read <- function(component) {
      n <- as.numeric(info$component_counts[[component]])
      rows <- vector("list", n)
      offset <- 0
      while (offset < n) {
        page <- scworkbench::wb_art_graph_slice(ctx$b, x$id, component,
          offset = format(offset, scientific = FALSE, trim = TRUE))
        if (!length(page) || offset + length(page) > n)
          .abort("Unexpected retained graph component length for ", component, ".")
        rows[offset + seq_along(page)] <- page
        offset <- offset + length(page)
      }
      rows
    }
    list(read = read, authority = info$source_authority)
  }
  col <- function(rows, name) vapply(rows, `[[`, character(1), name)
  list(
    nodes = function() col(reader()$read("nodes"), "node_id"),
    incidences = function() {
      i <- reader()$read("incidences")
      data.frame(incidence_id = col(i, "incidence_id"), edge_id = col(i, "edge_id"),
        node_id = col(i, "node_id"), role = col(i, "role"),
        ordinal = vapply(i, `[[`, numeric(1), "ordinal"))
    },
    attributes = function() {
      r <- reader()
      .graph_attributes(r$read("attribute_fields"), r$read("attribute_values"))
    },
    bindings = function() {
      r <- reader()
      m <- r$read("binding_mappings")
      list(declarations = r$read("bindings"), mappings = data.frame(
        binding_id = col(m, "binding_id"), mapping_ordinal = col(m, "mapping_ordinal"),
        node_id = col(m, "node_id"), axis_id = col(m, "axis_id")),
        source_authority = r$authority)
    })
}

.graph_attributes <- function(fields, values) {
  out <- list(graph = data.frame(), node = data.frame(), edge = data.frame(), incidence = data.frame())
  key <- function(row) paste(row$scope, row$field_ordinal)
  indices <- split(seq_along(values), vapply(values, key, character(1)))
  for (field in fields) {
    rows <- values[indices[[key(field)]]]
    rows <- rows[order(vapply(rows, function(x) as.numeric(x$entity_ordinal), numeric(1)))]
    missing <- if (field$type == "bool") NA else NA_character_
    v <- vapply(rows, function(x) if (is.null(x$value)) missing else x$value, missing)
    if (field$type == "float64_le_hex") {
      decoded <- rep(NA_real_, length(v))
      good <- which(!is.na(v))
      if (length(good)) {
        bytes <- vapply(seq(1L, 15L, 2L), function(j)
          strtoi(substr(v[good], j, j + 1L), 16L), integer(length(good)))
        decoded[good] <- readBin(as.raw(t(bytes)), "double", length(good), endian = "little")
      }
      v <- decoded
    }
    if (!ncol(out[[field$scope]]))
      out[[field$scope]] <- data.frame(row.names = seq_along(v))
    out[[field$scope]][[field$name]] <- v
  }
  out
}
