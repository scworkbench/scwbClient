# Snapshot membership, decision evidence and chronological adjacency are not
# data dependencies. Follow upstream computational edges only.
.ancestry_graph <- function(dag, target, producer) {
  n <- dag$nodes
  e <- dag$edges
  product <- c("PRODUCES", "MATERIALIZES")
  e <- e[e$edge_type %in% c(product, "CONSUMES", "DERIVED_FROM"), , drop = FALSE]
  if (!any(e$to == target & e$from == producer & e$edge_type %in% product))
    .abort("Missing producer edge for ", target, ". Inspect ref$history().")
  parents <- split(e$from, e$to)
  ids <- frontier <- target
  repeat {
    frontier <- setdiff(unlist(parents[frontier], use.names = FALSE), ids)
    if (!length(frontier)) break
    ids <- c(ids, frontier)
  }
  e <- e[e$to %in% ids, , drop = FALSE]
  n <- n[n$id %in% ids, , drop = FALSE]
  if (anyDuplicated(n$id) || !setequal(n$id, ids))
    .abort("Ambiguous or missing nodes in the recorded ancestry.")
  producers <- unique(e[e$edge_type %in% product, c("from", "to")])
  if (anyDuplicated(producers$to))
    .abort("Multiple recorded producers for the same entity. Inspect ref$history().")
  # Deduplicate parallel bindings for sorting, preserve all for inspection.
  pending <- unique(e[c("from", "to")])
  ordered <- character()
  while (length(ids)) {
    ready <- sort(setdiff(ids, pending$to), method = "radix")
    if (!length(ready)) .abort("Cycle in recorded computational dependencies.")
    ordered <- c(ordered, ready)
    ids <- setdiff(ids, ready)
    pending <- pending[!pending$from %in% ready, , drop = FALSE]
  }
  n <- n[match(ordered, n$id), , drop = FALSE]
  list(nodes = n, edges = e,
       sources = n[!n$id %in% e$to & n$node_type != "run", , drop = FALSE])
}

.ancestry <- function(ctx, ref) {
  x <- .retained_ref(ctx, ref)
  graph <- .ancestry_graph(scworkbench::wb_prov_bundle_dag(ctx$b),
    paste(x$storage, x$id, sep = ":"), paste0("run:", x$run))
  nodes <- graph$nodes
  runs <- nodes[nodes$node_type == "run", , drop = FALSE]
  e <- graph$edges
  runs$snapshot_id[runs$run_id == x$run] <- x$scope
  details <- lapply(seq_len(nrow(runs)), function(i) {
    scworkbench::wb_prov_run_details(ctx$b, runs$run_id[i], snapshot_id = runs$snapshot_id[i])
  })
  names(details) <- runs$run_id
  out <- e[e$edge_type %in% c("PRODUCES", "MATERIALIZES"), , drop = FALSE]
  out$key <- .key(runs$snapshot_id[match(out$from, runs$id)], out$run_id, out$label)
  value <- function(v) if (length(v)) as.character(v)[1L] else NA_character_
  rows <- lapply(seq_along(details), function(i) {
    r <- details[[i]]$run
    pk <- r$runtime_fingerprint$operation_pack
    inputs <- unique(e$from[e$to == runs$id[i] & e$edge_type == "CONSUMES"])
    keys <- out$key[match(inputs, out$to)]
    keys[is.na(keys)] <- inputs[is.na(keys)]
    row <- data.frame(step = i, operation = r$op_name, version = value(r$operation_version),
      package = value(pk$package$name), package_version = value(pk$package$version),
      snapshot_id = runs$snapshot_id[i], run_id = runs$run_id[i],
      time = value(r$created_at), stringsAsFactors = FALSE)
    row$inputs <- list(keys)
    row$outputs <- list(unique(out$key[out$from == runs$id[i]]))
    row$params <- list(r$params)
    row$selectors <- list(r$symbolic_inputs)
    declared <- Filter(function(param) "default" %in% names(param), r$contract$interface$params)
    row$defaults <- list(stats::setNames(lapply(declared, function(p) p$default),
      vapply(declared, function(p) p$name, "")))
    row
  })
  steps <- do.call(rbind, rows)
  chronology <- steps[order(steps$time, steps$step, na.last = TRUE), , drop = FALSE]
  structure(c(list(key = x$key, steps = steps, chronology = chronology,
                   details = details), graph), class = "scwb_ancestry")
}

print.scwb_ancestry <- function(x, ...) {
  cat("Computational ancestry of ", x$key, "\n", sep = "")
  brief <- function(v) {
    if (is.null(v)) return("NULL")
    if (is.list(v) && length(v) <= 4L &&
        all(vapply(v, function(z) is.atomic(z) && length(z) == 1L, logical(1))))
      v <- unlist(v, use.names = FALSE)
    if (!is.atomic(v) || length(v) > 4L) return(paste0("[", length(v), " entries]"))
    substr(paste(v, collapse = ","), 1L, 70L)
  }
  for (i in seq_len(nrow(x$steps))) {
    p <- x$steps$params[[i]]
    cat(sprintf("%02d  %s\n", i, x$steps$operation[i]))
    ids <- x$steps$selectors[[i]]$cell_ids
    if (length(ids) && is.null(p$cell_ids)) p$cell_ids <- ids
    if (length(p)) cat("    ", paste(names(p), vapply(p, brief, ""), sep = "=", collapse = ", "), "\n", sep = "")
  }
  invisible(x)
}
