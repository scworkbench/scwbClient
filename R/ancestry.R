# Snapshot membership, decision evidence and chronological adjacency are not
# data dependencies. Follow recorded computational edges in the requested direction.
.ancestry_graph <- function(dag, target, producer) {
  .dependency_graph(dag, target, producer, downstream = FALSE)
}

.dependency_graph <- function(dag, target, producer, downstream) {
  n <- dag$nodes
  e <- dag$edges
  product <- c("PRODUCES", "MATERIALIZES")
  e <- e[e$edge_type %in% c(product, "CONSUMES", "DERIVED_FROM"), , drop = FALSE]
  if (!any(e$to == target & e$from == producer & e$edge_type %in% product))
    .abort("Missing producer edge for ", target, ". Inspect ref$history().")
  # Capsules cite evidence but are not computational steps. Never follow
  # their declared relationships into another branch of the investigation.
  capsules <- n$id[n$node_type %in% c("capsule", "capsule_output")]
  e <- e[!e$from %in% capsules & !e$to %in% capsules, , drop = FALSE]
  adjacent <- if (downstream) split(e$to, e$from) else split(e$from, e$to)
  ids <- frontier <- target
  repeat {
    frontier <- setdiff(unlist(adjacent[frontier], use.names = FALSE), ids)
    if (!length(frontier)) break
    ids <- c(ids, frontier)
  }
  n <- n[n$id %in% ids, , drop = FALSE]
  if (anyDuplicated(n$id) || !setequal(n$id, ids))
    .abort("Ambiguous or missing nodes in the recorded dependencies.")
  producers <- unique(e[e$edge_type %in% product & e$to %in% ids, c("from", "to")])
  if (anyDuplicated(producers$to))
    .abort("Multiple recorded producers for the same entity. Inspect ref$history().")
  e <- e[e$from %in% ids & e$to %in% ids, , drop = FALSE]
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
  if (downstream) {
    links <- dag$edges[dag$edges$from %in% n$id & dag$edges$edge_type == "CONSUMES" &
      dag$edges$to %in% dag$nodes$id[dag$nodes$node_type == "capsule"], , drop = FALSE]
    links$capsule_id <- sub("^capsule:", "", links$to)
    return(list(nodes = n, edges = e, capsules = links))
  }
  list(nodes = n, edges = e,
       sources = n[!n$id %in% e$to & n$node_type != "run", , drop = FALSE])
}

.ancestry <- function(ctx, ref) {
  .dependency_report(ctx, ref, downstream = FALSE)
}

.descendants <- function(ctx, ref) {
  .dependency_report(ctx, ref, downstream = TRUE)
}

.dependency_report <- function(ctx, ref, downstream) {
  x <- .retained_ref(ctx, ref)
  dag <- scworkbench::wb_prov_bundle_dag(ctx$b)
  target <- paste(x$storage, x$id, sep = ":")
  graph <- .dependency_graph(dag, target, paste0("run:", x$run), downstream)
  nodes <- graph$nodes
  runs <- nodes[nodes$node_type == "run", , drop = FALSE]
  # A join can consume other inputs outside the reachable subgraph. Show
  # their keys on the step without walking back up their branches.
  e <- if (downstream) dag$edges else graph$edges
  runs$snapshot_id[runs$run_id == x$run] <- x$scope
  details <- lapply(seq_len(nrow(runs)), function(i) {
    scworkbench::wb_prov_run_details(ctx$b, runs$run_id[i], snapshot_id = runs$snapshot_id[i])
  })
  names(details) <- runs$run_id
  out <- e[e$edge_type %in% c("PRODUCES", "MATERIALIZES"), , drop = FALSE]
  producers <- if (downstream) dag$nodes else runs
  out <- out[out$from %in% producers$id[producers$node_type == "run"], , drop = FALSE]
  out$key <- .key(producers$snapshot_id[match(out$from, producers$id)], out$run_id, out$label)
  out$key[out$to == target] <- x$key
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
  if (length(rows)) {
    steps <- do.call(rbind, rows)
  } else {
    steps <- data.frame(step = integer(), operation = character(), version = character(),
      package = character(), package_version = character(), snapshot_id = character(),
      run_id = character(), time = character(), stringsAsFactors = FALSE)
    for (field in c("inputs", "outputs", "params", "selectors", "defaults"))
      steps[[field]] <- list()
  }
  chronology <- steps[order(steps$time, steps$step, na.last = TRUE), , drop = FALSE]
  structure(c(list(key = x$key, steps = steps, chronology = chronology,
                   details = details), graph), class = if (downstream) "scwb_descendants" else "scwb_ancestry")
}

print.scwb_ancestry <- function(x, ...) {
  cat("Computational ancestry of ", x$key, "\n", sep = "")
  .print_dependency_steps(x)
}

print.scwb_descendants <- function(x, ...) {
  cat("Computational descendants of ", x$key, "\n", sep = "")
  if (!nrow(x$steps)) cat("No recorded downstream runs.\n")
  .print_dependency_steps(x)
  ids <- unique(x$capsules$capsule_id)
  if (length(ids)) cat("Linked capsules: ", paste(ids, collapse = ", "), "\n", sep = "")
  invisible(x)
}

.print_dependency_steps <- function(x) {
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
