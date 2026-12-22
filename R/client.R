.open <- function(ctx) {
  if (ctx$closed) .abort("This client is closed.")
  if (ctx$pid != Sys.getpid()) .abort("Open a new client in this process.")
}

.require_writer <- function(ctx) {
  if (!ctx$read_only) return(invisible(NULL))
  root <- if (!identical(ctx$root, paste0(ctx$path, ".sessions")))
    paste0(", workspace_root = ", deparse1(ctx$root)) else ""
  .abort("This client is read-only. Only if this is your authorized working copy, ",
         "save any needed keys with keys <- wb$keys(refs) before reopening.\n",
         "wb$close()\n",
         "wb <- scwbClient::scwb_open(", deparse1(ctx$path),
         ", packs = ", deparse1(ctx$activated), root,
         ", read_only = FALSE)\n",
         "Retained results remain available. Restore saved refs with refs <- wb$reopen(keys) ",
         "and select operations again from wb$ops.")
}

.writable <- function(ctx) {
  .open(ctx)
  .require_writer(ctx)
  if (ctx$paused) .abort("Execution paused. Inspect the checkpoint and use wb$resume() or reopen.")
}

.release_view <- function(s) {
  if (!is.null(s$staging_bundle))
    scworkbench::wb_close_bundle(scworkbench::wb_session_view(s))
}

.close <- function(ctx) {
  if (ctx$closed) return(invisible(FALSE))
  .open(ctx)
  ctx$closed <- TRUE
  on.exit(scworkbench::wb_close_bundle(ctx$b))
  .release_view(ctx$s)
  invisible(TRUE)
}

.resume <- function(ctx, workspace) {
  .check_catalog(ctx)
  .require_writer(ctx)
  if (is.null(workspace)) workspace <- ctx$s$durable$workspace
  if (!.text(workspace)) .abort("Choose a workspace path from wb$sessions().")
  workspace <- normalizePath(workspace, mustWork = TRUE)
  if (!is.null(ctx$s) && !identical(workspace, ctx$s$durable$workspace))
    .abort("To switch active workspaces, open a separate client.")
  s <- scworkbench::wb_session_resume(ctx$b, workspace)
  old <- ctx$s
  ctx$s <- s
  ctx$paused <- FALSE
  .release_view(old)
  invisible(s$session_id)
}

# Never retry an execution or a publication when its completion is uncertain.
.mutate <- function(ctx, label, action) {
  ctx$paused <- TRUE
  value <- tryCatch(force(action), error = function(e) {
    stop(errorCondition(paste0(label, " failed. ", conditionMessage(e),
      "\nInspect wb$history() and wb$sessions() before resuming. Workspace ",
      ctx$s$durable$workspace), class = "scwb_client_error", parent = e))
  })
  ctx$paused <- FALSE
  value
}

.execute <- function(ctx, spec, inputs, expressions) {
  .writable(ctx)
  # Catch a common selector mix-up before opening or pausing a writer.
  cells <- inputs[["cell_set"]]
  if (is.character(cells) && length(cells) > 1L && "cell_ids" %in% names(spec$controls)) {
    arg <- expressions[["cell_set"]]
    name <- if (is.symbol(arg)) deparse1(arg, backtick = TRUE) else "selected_ids"
    .abort(spec$op_name, " expects one registered name in cell_set. Received ", length(cells),
           " values. For explicit cell IDs use cell_ids = ", name,
           " instead of cell_set. Omitting both selects the default population.")
  }
  # Resolve before creating a session. Only the exact chosen reference enters provenance.
  for (slot in names(inputs)) {
    if (inherits(inputs[[slot]], "scwb_outputs"))
      inputs[[slot]] <- .choose_output(ctx, spec, slot, inputs[[slot]], expressions[[slot]])
  }
  for (slot in intersect(names(inputs), names(spec$inputs))) {
    input <- spec$inputs[[slot]]
    x <- inputs[[slot]]
    if (identical(input$kind, "cell_vector") && inherits(x, "scwb_ref") &&
        x$kind %in% c("obs_table", "feature_table")) {
      ref <- .resolve(ctx, x)
      hint <- .conversion_hint(ctx, .named(list(ref), ref$output), input)
      if (length(hint))
        .abort(spec$op_name, " argument ", slot, " requires cell_vector, got ", ref$kind, ".", hint)
    }
  }
  values <- lapply(inputs, function(x) .input(ctx, x))
  if (is.null(ctx$s)) {
    if (!identical(.workspace_path(ctx$root), ctx$root))
      .abort("Workspace root changed. Reopen with a stable location.")
    ctx$s <- scworkbench::wb_session_create(ctx$b, workspace_root = ctx$root)
  }
  monitor <- .progress_start(ctx, spec$op_name)
  on.exit(.progress_stop(monitor), add = TRUE)
  result <- .with_progress(monitor, .mutate(ctx, spec$op_name,
    scworkbench::wb_client_run(ctx$s, ctx$b, spec$op_name, inputs = values)))
  ctx$s <- result$session
  .staged(ctx, result$run)
}

# Only promise staging before promotion and with a matching active checkpoint.
.keep_error <- function(ctx, e) {
  workspace <- ctx$s$durable$workspace
  if (ctx$closed || !.text(workspace) || ctx$pid != Sys.getpid()) stop(e)
  active <- tryCatch({
    sessions <- scworkbench::wb_session_list(ctx$root)
    any(sessions$workspace == workspace & sessions$session_id == ctx$s$session_id &
        sessions$state == "active", na.rm = TRUE)
  }, error = function(e) FALSE)
  recorded <- tryCatch(any(names(ctx$s$runs) %in% scworkbench::wb_run_history(ctx$b)$run_id),
                       error = function(e) NA)
  if (isTRUE(recorded))
    .abort(conditionMessage(e), "\nSession runs appear in wb$history(). Check wb$results() before any further publication. Workspace ", workspace)
  hint <- if (active && isFALSE(recorded) && !ctx$paused && length(ctx$s$runs))
    paste0("Publication did not start. Outputs are still staged. Inspect wb$staged() and ",
           "retry retention without rerunning the operation. After reopening, use ")
  else
    "Check wb$history() and wb$sessions() before retrying. Only if publication did not commit and the workspace is active, use "
  stop(errorCondition(paste0(conditionMessage(e), "\n", hint,
    "wb$resume(", encodeString(workspace, quote = '"'), "), then wb$staged() and wb$get(key)."),
    class = "scwb_client_error", parent = e))
}

.keep <- function(ctx, refs, prefix, description, include, warn, expressions = NULL) {
  tryCatch(.publish(ctx, refs, prefix, description, include, warn, expressions),
           error = function(e) .keep_error(ctx, e))
}

.publish <- function(ctx, refs, prefix, description, include, warn, expressions) {
  .writable(ctx)
  .check_catalog(ctx)
  choice <- .retention_plan(ctx, refs, include, expressions)
  refs <- choice$refs
  keys <- choice$keys
  omitted <- choice$plan[!choice$plan$selected, , drop = FALSE]
  if (!is.logical(warn) || length(warn) != 1L || is.na(warn)) .abort("Use TRUE or FALSE for .warn.")
  if (warn && nrow(omitted)) {
    labels <- paste0(omitted$operation, "$", omitted$output)
    message("Before retention: ", nrow(omitted), " unselected outputs (",
      paste(unique(labels), collapse = ", "), "). Core may retain required companions.")
    warning(warningCondition(paste0("Unselected staged outputs may remain unresolved. ",
      "Preview with wb$plan_keep(...) and add staged keys via .include before calling keep()."),
      class = "scwb_unselected_outputs", omitted = omitted, call = NULL))
  }
  monitor <- .progress_start(ctx, "Retention", publish = TRUE)
  on.exit(.progress_stop(monitor), add = TRUE)
  ctx$counts <- NULL
  rec <- .with_progress(monitor, .mutate(ctx, "Retention", scworkbench::wb_client_promote(
    ctx$b, ctx$s, outputs = unname(lapply(refs, .native)),
    name_prefix = prefix, description = description)))
  if (!is.null(ctx$baseline)) .refresh_counts(ctx)
  ctx$receipt <- rec$promoted
  ctx$s <- NULL
  on.exit(.release_view(rec$session), add = TRUE)
  p <- rec$promoted
  if (any(p$status == "error") || !identical(rec$session$durable$state, "promoted"))
    .abort("Inspect wb$receipt() and wb$history() before any further publication.")
  for (rid in unique(p$run_id[p$status == "ok"])) {
    kept <- .retained(ctx, rec$provenance_snapshot_id, rid)
    for (n in p$output[p$run_id == rid & p$status == "ok"]) {
      old <- .key(rec$session$session_id, rid, n)
      ctx$saved[[old]] <- kept[[n]]
    }
  }
  selected <- lapply(keys, function(k) ctx$saved[[k]])
  if (any(vapply(selected, function(x) is.null(x) || x$state != "retained", logical(1))))
    .abort("Publication completed but references are unresolved. Inspect wb$receipt() and wb$history().")
  ctx$recent <- utils::head(c(unname(selected), ctx$recent), 3L)
  if (warn && nrow(omitted))
    message("Retention finished. Check wb$handoff() for unresolved outputs and wb$receipt() for companions.")
  if (warn) .review_advisory(ctx, rec$provenance_snapshot_id)
  .outputs(.named(selected, names(refs)))
}

.summary <- function(ctx) {
  .open(ctx)
  data <- scworkbench::wb_client_discover(ctx$b, include_op_interfaces = FALSE,
                                          include_vectors = FALSE, include_feature_sets = FALSE)
  list(path = ctx$path, read_only = ctx$read_only, paused = ctx$paused,
       workspace = ctx$s$durable$workspace, matrices = data$matrices,
       spaces = data$spaces, cell_sets = data$cell_sets, packs = ctx$registry,
       activated = ctx$activated, operations = length(ctx$specs))
}

# Resolve symlinked ancestors even when the last directory does not exist yet.
.workspace_path <- function(path) {
  path <- path.expand(path)
  if (!startsWith(path, "/")) path <- file.path(getwd(), path)
  if (dir.exists(path)) return(normalizePath(path, mustWork = TRUE))
  if (file.exists(path) || .text(Sys.readlink(path)))
    .abort("Workspace root is not a directory.")
  if (basename(path) %in% c(".", "..")) .abort("Resolve the parent of the workspace directory first.")
  parent <- dirname(path)
  if (identical(parent, path)) .abort("Cannot resolve workspace root.")
  file.path(.workspace_path(parent), basename(path))
}

scwb_open <- function(path, packs = character(), workspace_root = NULL,
                      read_only = FALSE, resume = NULL,
                      progress = getOption("scwbClient.progress", TRUE),
                      interval = getOption("scwbClient.interval", 30), immutable = FALSE,
                      recovery = getOption("scwbClient.recovery", TRUE),
                      quiet = getOption("scwbClient.quiet", FALSE)) {
  if (!is.logical(quiet) || length(quiet) != 1L || is.na(quiet))
    .abort("Set quiet to TRUE or FALSE.")
  if (!is.logical(recovery) || length(recovery) != 1L || is.na(recovery))
    .abort("Set recovery to TRUE or FALSE.")
  if (!is.logical(progress) || length(progress) != 1L || is.na(progress))
    .abort("Set progress to TRUE or FALSE.")
  if (!is.numeric(interval) || length(interval) != 1L || !is.finite(interval) || interval < 1)
    .abort("Set interval to at least one second.")
  if (!.text(path) || !dir.exists(path)) .abort("Supply an existing bundle directory. For a new source, see scwb_help('import').")
  if (!is.logical(read_only) || length(read_only) != 1L || is.na(read_only))
    .abort("read_only must be TRUE or FALSE.")
  if (read_only && !is.null(resume)) .abort("Cannot resume in read-only mode.")
  ctx <- new.env(parent = emptyenv())
  ctx$path <- normalizePath(path, mustWork = TRUE)
  ctx$root <- .monitor_root(ctx$path, workspace_root)
  ctx$pid <- Sys.getpid()
  ctx$owner <- new.env(parent = emptyenv())
  ctx$saved <- new.env(parent = emptyenv())
  ctx$quiet <- quiet
  ctx$progress <- progress
  ctx$interval <- interval
  ctx$read_only <- read_only
  ctx$closed <- ctx$paused <- FALSE
  ctx$b <- scworkbench::wb_open_bundle(ctx$path, read_only = read_only, immutable = immutable)
  ready <- FALSE
  on.exit(if (!ready) .close(ctx))
  wb <- new.env(parent = emptyenv())
  class(wb) <- "scwb_client"
  wb$refresh <- function(packs = character()) .refresh(ctx, wb, packs)
  wb$activate <- function(...) {
    packs <- list(...)
    if (!length(packs) || !all(vapply(packs, function(p) is.character(p) && length(p) > 0L, logical(1))))
      .abort("Supply installed pack package names.")
    .refresh(ctx, wb, unlist(packs, use.names = FALSE))
  }
  wb$import_adapters <- function() { .open(ctx); ctx$adapters }
  wb$import_source <- function(x, source_type, base, auto = TRUE) {
    .import_writer(ctx)
    ctx$counts <- NULL
    imported <- scworkbench::wb_external_import(ctx$b, x, source_type, base,
                                                   adapters = ctx$adapters, auto = auto)
    if (!is.null(ctx$baseline)) .refresh_counts(ctx)
    .import_report(imported)
  }
  wb$import_seurat <- function(x, auto = TRUE)
    wb$import_source(x, "Seurat", .seurat_base, auto)
  wb$plan_adoption <- function(source_ref, capture = NULL) {
    .open(ctx)
    scworkbench::wb_external_plan(ctx$b, source_ref, capture, adapters = ctx$adapters)
  }
  wb$adopt <- function(source_ref, selection, capture = NULL) {
    .import_writer(ctx)
    ctx$counts <- NULL
    adopted <- scworkbench::wb_external_adopt(ctx$b, source_ref, selection, capture, adapters = ctx$adapters)
    if (!is.null(ctx$baseline)) .refresh_counts(ctx)
    adopted
  }
  wb$adoption_receipts <- function() {
    .open(ctx)
    scworkbench::wb_external_receipts(ctx$b)
  }
  wb$replay_adoption <- function(receipt, capture = NULL) {
    .open(ctx)
    scworkbench::wb_external_replay(ctx$b, receipt, capture, adapters = ctx$adapters)
  }
  wb$methods <- scwb_methods
  wb$search <- function(query = "", ..., produces = NULL, from = NULL,
                         include_deprecated = FALSE, explain = FALSE, scope = c("all", "active"))
    .search(ctx, query, list(...), produces, from, include_deprecated, explain, match.arg(scope))
  wb$method <- function(operation, format = c("text", "list"), section = NULL)
    .method(.find_op(ctx, operation), match.arg(format), section)
  wb$validation <- function(operation, format = c("text", "list"))
    .validation(.find_op(ctx, operation), match.arg(format))
  wb$example <- function(operation, from = NULL, format = c("text", "list"))
    .example(ctx, operation, from, match.arg(format))
  wb$overview <- function() .overview(ctx)
  wb$help <- function(operation) .help_op(.find_op(ctx, operation), ctx$examples)
  wb$inputs <- function(operation) .inputs(ctx, .find_op(ctx, operation))
  wb$suggest <- function(from = NULL, query = "", limit = 10L, scope = c("active", "all"))
    .suggest(ctx, from, query, limit, match.arg(scope))
  wb$guide <- function(operation, from = NULL, format = c("text", "list", "compact")) {
    format <- match.arg(format)
    if (format == "compact") return(.compact_guide(.guide(ctx, operation, from, display = FALSE)))
    .guide(ctx, operation, from, display = format == "text")
  }
  wb$plot <- function(space, ...) .map_plot(ctx, space, ...)
  wb$dotplot <- function(matrix, features, group_by, ...) .dot_plot(ctx, matrix, features, group_by, ...)
  wb$summary <- function() .summary(ctx)
  wb$status <- function() { .open(ctx); scwb_status(ctx$path, ctx$root) }
  wb$wait <- function(session_id = NULL, timeout = 60, poll = 1) {
    .open(ctx)
    scwb_wait(ctx$path, session_id, timeout, poll, ctx$root)
  }
  wb$sessions <- function() { .open(ctx); scworkbench::wb_session_list(ctx$root) }
  wb$resume <- function(workspace = NULL) .resume(ctx, workspace)
  wb$staged <- function() .index(ctx, TRUE)
  wb$results <- function(...) {
    if (...length()) .abort('Filter the returned table, e.g. subset(wb$results(), kind == "matrix").')
    .index(ctx, FALSE)
  }
  wb$get <- function(key) .get_ref(ctx, key)
  wb$handoff <- function(required = character()) .handoff(ctx, required)
  wb$verify <- function(required = character(), progress = FALSE) .verify(ctx, required, progress)
  wb$keys <- function(refs) .keys(ctx, refs)
  wb$reopen <- function(keys) .reopen(ctx, keys)
  wb$edges <- function(ref, max_edges = 1000000L) .edges(ctx, ref, max_edges)
  wb$history <- function(ref = NULL) .history(ctx, ref)
  wb$schema <- scwb_schema
  wb$load <- function(ref) .load(ctx, ref)
  wb$data <- function(ref) .result_data(ctx, ref)
  wb$describe <- function(ref) .describe_result(ctx, ref)
  wb$preview <- function(ref, n = 6L) .preview_result(ctx, ref, n)
  wb$export <- function(ref, path) .export_result(ctx, ref, path)
  wb$plan_keep <- function(..., .include = character())
    .retention_plan(ctx, list(...), .include, as.list(substitute(list(...)))[-1L])$plan
  wb$keep <- function(..., .prefix = NULL, .description = NULL, .include = character(), .warn = TRUE) {
    refs <- list(...)
    single <- missing(.include) && length(refs) == 1L && is.null(names(refs)) &&
      inherits(refs[[1L]], "scwb_ref")
    saved <- .keep(ctx, refs, .prefix, .description, .include, .warn,
                   as.list(substitute(list(...)))[-1L])
    if (!ctx$quiet) message("Retained ", length(saved),
      if (length(saved) == 1L) " selected output." else " selected outputs.",
      " After reopening, use wb$results() or ", .reuse_call(ctx$recent[[1L]]))
    if (single) unclass(saved)[[1L]] else saved
  }
  wb$capsule <- function(name, inputs, script, outputs, purpose, rationale, catalog_review,
                         description = NULL, parameters = list(), command = NULL, runtime = list(),
                         executed_at = NULL, created_by = NULL, language = NULL, family_hint = NULL,
                         relationships = list(), limitations = list()) {
    .writable(ctx)
    .check_catalog(ctx)
    if (!is.null(ctx$s))
      .abort("Finish the active session with wb$keep() before registering a capsule.")
    if (any(family_hint %in% c("decision_note", "decision_review")))
      .abort("For decisions use wb$decide(), wb$revise_decision() or wb$resolve_decision().")
    bindings <- .capsule_inputs(ctx, inputs)
    scworkbench::wb_capsule_register(ctx$b, name = name, inputs = bindings, script = script,
      outputs = outputs, purpose = purpose, rationale = rationale, catalog_review = catalog_review,
      description = description, parameters = parameters, command = command, runtime = runtime,
      executed_at = executed_at, created_by = created_by, language = language,
      family_hint = family_hint, relationships = relationships, limitations = limitations)
  }
  wb$decide <- function(title, rationale, evidence, decided_by, alternatives = NULL,
                        uncertainty = NULL, recorded_by = decided_by, decided_at = NULL,
                        correction_of = NULL, supersedes = NULL)
    .decide(ctx, title, rationale, evidence, decided_by, alternatives, uncertainty,
            recorded_by, decided_at, correction_of, supersedes)
  wb$revise_decision <- function(current_decision_id, title, rationale, evidence, decided_by,
                                  alternatives = NULL, uncertainty = NULL, recorded_by = decided_by,
                                  decided_at = NULL) {
    # NULL means creation to .decide(). Leave stale-ID checks there for exact retries.
    target <- .decision_text(current_decision_id, "current_decision_id")
    .decide(ctx, title, rationale, evidence, decided_by, alternatives, uncertainty,
            recorded_by, decided_at, correction_of = NULL, supersedes = target)
  }
  wb$decisions <- function(for_result = NULL, include_history = FALSE)
    .decisions(ctx, for_result, include_history)
  wb$review_decisions <- function() .review_decisions(ctx)
  wb$resolve_decision <- function(review, action, reason, decided_by, rationale = NULL)
    .resolve_decision(ctx, review, action, reason, decided_by, rationale)
  wb$decision <- function(capsule_id) .decision(ctx, capsule_id)
  wb$receipt <- function() { .open(ctx); ctx$receipt }
  wb$recovery <- function(enabled = TRUE) {
    top_level <- sys.nframe() == 1L
    .recovery_enable(ctx, enabled, top_level)
  }
  wb$close <- function() .close(ctx)
  wb$refresh(packs)
  if (!is.null(resume)) wb$resume(resume)
  top_level <- sys.nframe() == 1L
  if (!quiet) {
    .opening_message(ctx)
    if (recovery) .recovery_enable(ctx, TRUE, top_level)
  }
  ready <- TRUE
  wb
}

print.scwb_client <- function(x, ...) {
  s <- x$summary()
  cat("scwbClient  ", s$path, if (s$read_only) " (read-only)" else "", "\n",
      s$operations, " operations   ", nrow(s$matrices), " matrices   ", nrow(s$spaces), " spaces\n", sep = "")
  if (!is.null(s$workspace)) cat("Workspace ", s$workspace, "\n", sep = "")
  if (s$paused) cat("Execution paused. Inspect sessions before resuming.\n")
  invisible(x)
}

# Inventory only. Never infer completion, cluster counts or execution devices
# from output names, and never load assay/model payloads as a side effect.
.overview <- function(ctx) {
  info <- .summary(ctx)
  index <- .index(ctx, FALSE)
  sessions <- scwb_status(ctx$path, ctx$root)
  c(info, list(cells = length(scworkbench::wb_cells(ctx$b, cell_set = "all")),
               retained = index[index$state == "retained", , drop = FALSE],
               unresolved = index[index$state != "retained", , drop = FALSE],
               decisions = .decisions(ctx), staged = .index(ctx, TRUE), sessions = sessions))
}

# A missing binding still returns NULL for is.null() and is.function() probes.
# R resolves $ before trying to call the result, so give the hint on lookup.
`$.scwb_client` <- function(x, name) {
  if (exists(name, envir = x, inherits = FALSE)) return(x[[name]])
  hint <- switch(name,
    meta = "Inspect wb$summary() or wb$results().",
    run_op = "Use wb$search() and wb$guide(operation), then call wb$ops$namespace$operation(...).",
    if (!is.null(.result_format(name, NULL))) .primitive_hint(name) else {
      near <- agrep(name, ls(x), max.distance = 1L, value = TRUE)
      if (nchar(name) >= 4L && length(near) == 1L) paste0("Did you mean wb$", near, "()?")
      else "Use ls(wb) for client bindings or wb$search() for operations."
    })
  message("No client binding wb$", name, ". ", hint)
  NULL
}

.primitive_hint <- function(kind) {
  read <- if (kind == "model_ref") "Pass the reference to an operation." else
    if (kind == "graph") "Use wb$data(ref) after retention." else "Use wb$data(ref) or ref$data()."
  paste(kind, "is a primitive kind.", read, "Inspect ref$methods().")
}
