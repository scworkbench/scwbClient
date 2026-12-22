# Keys are scoped to one open bundle. The owner token contains no bundle handle.
.key <- function(scope, run, output) paste(scope, run, output, sep = "/")

.ref <- function(ctx, scope, run, output, kind, state, operation, storage = "run", id = NA_character_) {
  x <- list2env(list(owner = ctx$owner, scope = scope, run = run, output = output,
                     kind = kind, state = state, operation = operation, storage = storage, id = id,
                     key = .key(scope, run, output)), parent = emptyenv())
  attr(x, "client") <- rlang::new_weakref(ctx)
  class(x) <- "scwb_ref"
  lockEnvironment(x, bindings = TRUE)
  x
}

print.scwb_ref <- function(x, ...) {
  cat("<", x$kind, "> ", x$state, "  ", x$key, "\n", sep = "")
  if (x$state == "unresolved") cat("  Inspect wb$history(ref)\n")
  else cat("  ", .result_format(x$kind), "  ", .read_example(x), "\n", sep = "")
  available <- tryCatch(x$methods(), error = function(e) NULL)
  if (length(available)) cat("  Methods  ", paste0(available, "()", collapse = "  "), "\n", sep = "")
  invisible(x)
}

.outputs <- function(x) structure(x, class = "scwb_outputs")

# Base iterators call as.list() before selecting positional elements. Strip
# the collection class there, while keeping direct lookups strictly named.
as.list.scwb_outputs <- function(x, ...) unclass(x)

`$.scwb_outputs` <- function(x, name) {
  # An actual output always has priority, including an output named keep.
  if (name == "keep" && !name %in% names(x) && length(x)) {
    force(x)
    return(function(.prefix = NULL, .description = NULL, .include = character(), .warn = TRUE)
      .keep(.ref_client(unclass(x)[[1L]]), unclass(x), .prefix, .description, .include, .warn))
  }
  x[[name]]
}

`[[.scwb_outputs` <- function(x, i, ...) {
  if (!.text(i) || !i %in% names(x))
    .abort("Select an exact output name from ", paste(names(x), collapse = ", "),
           if (.text(i) && length(x)) paste0(". To find a downstream operation, try ",
             "result[[", encodeString(names(x)[1L], quote = '"'), "]]$next_ops(",
             encodeString(i, quote = '"'), "). Replace result with your collection."))
  unclass(x)[[i]]
}

print.scwb_outputs <- function(x, ...) {
  for (n in names(x)) {
    ref <- x[[n]]
    cat("$", n, "  ", .result_format(ref$kind), "  ", ref$state, "  ", ref$key, "\n", sep = "")
    cat("  ", .data_hint(ref, paste0("result[[", encodeString(n, quote = '"'), "]]")), "\n", sep = "")
  }
  invisible(x)
}

.staged <- function(ctx, run) {
  nm <- names(run$outputs)
  .outputs(.named(lapply(nm, function(n)
    .ref(ctx, ctx$s$session_id, run$run_id, n, run$outputs[[n]]$kind, "staged", run$op_name)), nm))
}

# A retained output can have several bindings. An artifact ID takes priority.
# Direct materializations require an unambiguous binding of the right kind.
.retained <- function(ctx, snapshot, run, details = NULL) {
  if (is.null(details))
    details <- scworkbench::wb_prov_run_details(ctx$b, run, snapshot_id = snapshot)
  d <- details$outputs
  links <- details$entity_bindings
  .named(lapply(seq_len(nrow(d)), function(i) {
    n <- d$output_name[i]
    kind <- d$primitive_kind[i]
    id <- d$artifact_id[i]
    storage <- "artifact"
    if (!.text(id)) {
      storage <- switch(kind, space = "space", space_2d = "space", matrix = "matrix", "unknown")
      ids <- unique(links$entity_id[which(links$direction == "output" &
                  links$binding_name == n & links$entity_kind == storage)])
      if (storage == "unknown" || !.text(ids))
        return(.ref(ctx, snapshot, run, n, kind, "unresolved", details$run$op_name, "unknown"))
      id <- ids
    }
    .ref(ctx, snapshot, run, n, kind, "retained", details$run$op_name, storage, id)
  }), d$output_name)
}

.index <- function(ctx, staged) {
  .open(ctx)
  rows <- list()
  add <- function(r, op) data.frame(key = r$key, operation = op, output = r$output,
     kind = r$kind, state = r$state, storage = r$storage, id = r$id, stringsAsFactors = FALSE)
  if (staged) {
    for (run in ctx$s$runs) {
      refs <- .staged(ctx, run)
      rows <- c(rows, lapply(unclass(refs), add, op = run$op_name))
    }
  } else {
    h <- scworkbench::wb_run_history(ctx$b)
    for (i in seq_len(nrow(h))) {
      refs <- .retained(ctx, h$snapshot_id[i], h$run_id[i])
      rows <- c(rows, lapply(refs, add, op = h$op_name[i]))
    }
  }
  if (!length(rows)) return(data.frame(key = character(), operation = character(),
    output = character(), kind = character(), state = character(), storage = character(), id = character()))
  ans <- do.call(rbind, unname(rows))
  rownames(ans) <- NULL
  ans
}

.get_ref <- function(ctx, key) {
  .open(ctx)
  if (inherits(key, "scwb_ref")) .abort("Use wb$get(ref$key) for a retained reference. Save wb$keys(saved) for reuse with wb$reopen().")
  if (!.text(key)) .abort("Supply a key from wb$results() or wb$staged().")
  parts <- strsplit(key, "/", fixed = TRUE)[[1L]]
  if (length(parts) != 3L || any(!nzchar(parts))) .abort("Invalid result key.")
  if (identical(parts[1], ctx$s$session_id)) {
    run <- ctx$s$runs[[parts[2]]]
    if (is.null(run)) .abort("Unknown staged run.")
    return(.staged(ctx, run)[[parts[3]]])
  }
  out <- .retained(ctx, parts[1], parts[2])[[parts[3]]]
  if (is.null(out)) .abort("Unknown retained output.")
  out
}

.resolve <- function(ctx, x) {
  .open(ctx)
  if (!inherits(x, "scwb_ref") || !identical(x$owner, ctx$owner))
    .abort("Expected a reference from this client. Reopen retained results with wb$get(key) or wb$reopen(saved_keys).")
  if (x$state == "staged") {
    if (identical(x$scope, ctx$s$session_id) && !is.null(ctx$s$runs[[x$run]])) return(x)
    x <- ctx$saved[[x$key]]
    if (is.null(x)) .abort("This staged reference was not retained in the current context.")
  }
  if (x$state != "retained") .abort("No unambiguous binding for ", x$key, ". Inspect its history.")
  life <- scworkbench::wb_entity_lifecycle(ctx$b, entity_kind = x$storage, entity_id = x$id)
  if (nrow(life) && !all(life$lifecycle_state == "current"))
    .abort("Result is no longer current: ", x$key)
  present <- switch(x$storage,
    space = nrow(scworkbench::wb_space_info(ctx$b, x$id)) == 1L,
    matrix = nrow(scworkbench::wb_matrix_info(ctx$b, x$id)) == 1L,
    artifact = x$id %in% scworkbench::wb_art_list(ctx$b)$artifact_id, FALSE)
  if (!present) .abort("Saved result is unavailable: ", x$key)
  x
}

.native <- function(x) switch(x$storage,
  run = scworkbench::wb_ref_run(x$run, x$output),
  artifact = scworkbench::wb_ref_artifact(x$id, x$output),
  matrix = x$id, space = x$id, .abort("Unsupported reference."))

.input <- function(ctx, x) {
  if (inherits(x, "scwb_outputs")) .abort("Select a single named output, for example fit$space.")
  if (inherits(x, "scwb_ref")) return(.native(.resolve(ctx, x)))
  if (is.list(x) && !is.object(x)) return(lapply(x, function(y) .input(ctx, y)))
  x
}

.load <- function(ctx, ref) .load_resolved(ctx, .resolve(ctx, ref))

.load_resolved <- function(ctx, x) {
  switch(x$storage,
    space = scworkbench::wb_space(ctx$b, x$id),
    matrix = scworkbench::wb_matrix(ctx$b, x$id),
    scworkbench::wb_client_load(ctx$b, .native(x), session = ctx$s))
}

.history <- function(ctx, ref) {
  .open(ctx)
  if (is.null(ref)) return(scworkbench::wb_run_history(ctx$b))
  if (!inherits(ref, "scwb_ref") || !identical(ref$owner, ctx$owner))
    .abort("Choose a reference from this client.")
  if (ref$state == "staged") {
    if (identical(ref$scope, ctx$s$session_id))
      return(scworkbench::wb_session_dag_run_details(ctx$s, ref$run, ctx$b))
    ref <- .resolve(ctx, ref)
  }
  scworkbench::wb_prov_run_details(ctx$b, ref$run, snapshot_id = ref$scope)
}

.retained_ref <- function(ctx, x) {
  if (.text(x)) x <- .get_ref(ctx, x)
  ref <- .resolve(ctx, x)
  if (ref$state != "retained")
    .abort("Evidence must be retained. Use wb$keep() first.")
  ref
}

.capsule_inputs <- function(ctx, inputs) {
  labels <- names(inputs)
  if (!(is.list(inputs) || is.character(inputs)) || !is.null(dim(inputs)) ||
      !length(inputs) || is.null(labels) || anyNA(labels) || anyDuplicated(labels) ||
      any(!nzchar(trimws(labels))) || any(grepl("[[:cntrl:]]", labels)))
    .abort("Supply uniquely named retained references or keys as inputs.")
  lapply(as.list(inputs), function(x) {
    ref <- .retained_ref(ctx, x)
    scworkbench::wb_ref_entity(ref$storage, ref$id)
  })
}
