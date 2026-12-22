.abort <- function(...) stop(paste0(...), call. = FALSE)
.text <- function(x) is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x)
.named <- function(x, nm) { names(x) <- nm; x }

.registry <- function() {
  p <- scworkbench::wb_operation_packs()
  p[, c("namespace", "package", "version", "pack_sha256", "manifest_sha256"), drop = FALSE]
}

.activate <- function(packs) {
  if (!is.character(packs) || anyNA(packs) || any(!nzchar(packs)))
    .abort("Supply installed pack package names.")
  if (!length(packs)) return(character())
  active <- .registry()
  registry <- .pack_names(active)
  # Resolve the full request before invoking any package code.
  resolved <- vapply(packs, .resolve_pack, "", registry = registry)
  for (p in setdiff(resolved, active$package)) scworkbench::wb_operation_pack_load(p)
  unique(unname(resolved))
}

.resolve_pack <- function(name, registry) {
  packages <- registry$package
  namespaces <- registry$namespace
  exact <- packages == name
  matches <- if (any(exact)) exact else tolower(packages) == tolower(name)
  hits <- which(matches | namespaces == name)
  if (length(hits) == 1L) return(packages[hits])

  labels <- sprintf("%s (namespace %s)", packages, namespaces)
  if (length(hits)) {
    stop(errorCondition(paste0("Ambiguous pack ", name, ". Matches ",
      paste(labels[hits], collapse = ", "),
      ". Use a unique canonical package name or resolve conflicting installations."),
      class = "scwb_ambiguous_pack", candidates = packages[hits], call = NULL))
  }
  hint <- ""
  if (length(packages)) {
    distance <- pmin(utils::adist(name, packages, ignore.case = TRUE),
                     utils::adist(name, namespaces, ignore.case = TRUE))
    nearest <- which.min(distance)
    hint <- paste0(" Closest installed pack is ", labels[nearest],
                   '. If trusted, use wb$activate("', packages[nearest], '").')
  }
  .abort("Unknown pack ", name, ".", hint,
         " Check wb$search() for installed packs or install the intended package.")
}

.check_catalog <- function(ctx) {
  .open(ctx)
  if (!identical(ctx$registry, .registry()))
    .abort("Activated packs changed. Review them and call wb$refresh() before execution.")
}

.schema <- function(x) {
  pars <- .named(x$params, vapply(x$params, function(p) p$name, character(1)))
  if (anyDuplicated(names(pars))) .abort("Repeated parameter in ", x$op_name)
  keys <- unique(c(names(x$inputs), names(pars), names(x$controls)))
  if (anyNA(keys) || any(!nzchar(keys)) || any(keys %in% c("...", ".dispatch", ".keys", ".args")))
    .abort("Unsupported argument name in ", x$op_name)
  for (key in keys) {
    entries <- Filter(Negate(is.null), list(x$inputs[[key]], pars[[key]], x$controls[[key]]))
    types <- unique(unlist(lapply(entries, function(p) {
      if (!is.null(p$value_type)) p$value_type else if (!is.null(p$kind)) p$kind else p$type
    })))
    if (length(types) > 1L) .abort("Conflicting types for ", key, " in ", x$op_name)
  }
  keys
}

# Ordinary formals allow completion. Inspect the original call before forcing any
# argument so that R's partial matching never chooses a scientific parameter.
.generator <- function(.keys, .dispatch) {
  force(.keys); force(.dispatch)
  f <- function() {
    .args <- as.list(sys.call())[-1L]
    if (length(sys.call()) > 1L &&
        (is.null(names(.args)) || any(!nzchar(names(.args))) ||
         any(!names(.args) %in% .keys) || anyDuplicated(names(.args))))
      stop("Use exact, named operation arguments. See wb$help().", call. = FALSE)
    .dispatch(if (length(.args)) mget(names(.args), envir = environment(), inherits = FALSE) else list(), .args)
  }
  formals(f) <- as.pairlist(.named(rep(list(quote(expr = )), length(.keys)), .keys))
  f
}

.bind <- function(ctx, spec, generation) {
  force(spec); force(generation)
  .generator(.schema(spec), function(inputs, expressions) {
    .check_catalog(ctx)
    if (!identical(ctx$generation, generation))
      .abort("Obsolete operation handle. Select the function again from wb$ops.")
    .execute(ctx, spec, inputs, expressions)
  })
}

.refresh <- function(ctx, client, packs) {
  .open(ctx)
  packages <- union(as.character(ctx$activated), .activate(packs))
  # Hide private adoption operations from ordinary handles across the
  # process. Only this client's explicit package choices authorize intake.
  adapters <- .import_adapters(packages)
  other <- .import_adapters(setdiff(.registry()$package, packages))
  ids <- setdiff(scworkbench::wb_list_ops(), c(names(adapters), names(other)))
  specs <- .named(lapply(ids, scworkbench::wb_op_interface), ids)
  generation <- new.env(parent = emptyenv())
  ops <- new.env(parent = emptyenv())
  for (id in ids) {
    parts <- strsplit(id, "::", fixed = TRUE)[[1L]]
    ns <- if (length(parts) == 2L) parts[1L] else "core"
    name <- parts[length(parts)]
    if (is.null(ops[[ns]])) ops[[ns]] <- new.env(parent = emptyenv())
    if (!is.null(ops[[ns]][[name]])) .abort("Operation collision for ", id)
    ops[[ns]][[name]] <- .bind(ctx, specs[[id]], generation)
  }
  for (ns in ls(ops, all.names = TRUE)) lockEnvironment(ops[[ns]], bindings = TRUE)
  .bind_short_names(ops)
  lockEnvironment(ops, bindings = TRUE)
  ctx$examples <- .example_index(.registry(), specs)
  ctx$activated <- packages
  ctx$adapters <- adapters
  ctx$installed <- NULL
  ctx$specs <- specs
  ctx$registry <- .registry()
  ctx$generation <- generation
  client$ops <- ops
  invisible(ids)
}

.find_op <- function(ctx, id) {
  .check_catalog(ctx)
  if (!.text(id)) .abort("Specify an operation name.")
  specs <- .catalog_specs(ctx)
  ids <- names(specs)
  hits <- if (id %in% ids) id else ids[sub("^.*::", "", ids) == id]
  if (!length(hits))
    .abort("Unknown operation ", id, ". Use wb$search() to inspect installed packs.",
           if (!is.null(.result_format(id, NULL))) paste0(" ", .primitive_hint(id)))
  if (length(hits) > 1L) {
    choices <- paste0('wb$guide("', hits, '", format = "list")')
    stop(errorCondition(paste0("Ambiguous operation ", id, ". Choose a qualified name: ",
      paste(choices, collapse = " or ")), class = "scwb_ambiguous_operation",
      candidates = hits, call = NULL))
  }
  specs[[hits]]
}

.deprecated_op <- function(spec) {
  identical(spec[["method"]]$capabilities$lifecycle, "deprecated")
}

.search <- function(ctx, query, filters, produces, from, include_deprecated, explain, scope) {
  .check_catalog(ctx)
  if (!is.character(query) || length(query) != 1L || is.na(query)) .abort("Supply one search string.")
  if (!is.null(produces) && !.text(produces)) .abort("Supply one output primitive kind.")
  for (flag in list(include_deprecated, explain))
    if (!is.logical(flag) || length(flag) != 1L || is.na(flag))
      .abort("include_deprecated and explain must each be TRUE or FALSE.")
  if (length(filters) && (is.null(names(filters)) || any(!nzchar(names(filters))) ||
      anyDuplicated(names(filters)) || !all(vapply(filters, .text, logical(1)))))
    .abort("Supply unique named capabilities with one nonempty string each.")
  if (!is.null(from)) from <- .resolve(ctx, from)
  specs <- Filter(function(spec) {
    (include_deprecated || !.deprecated_op(spec)) &&
      (is.null(produces) || any(vapply(spec$produces, function(p)
        identical(p$primitive_kind, produces), logical(1))))
  }, .catalog_specs(ctx, scope))
  scores <- vapply(specs, .score, numeric(1), query = query)
  hits <- if (length(scores)) order(-scores, names(specs)) else integer()
  specs <- specs[hits[scores[hits] > 0]]
  if (!is.null(from)) {
    matches <- lapply(specs, .direct_matches, ctx = ctx, from = from)
    keep <- vapply(matches, NROW, integer(1)) > 0L
    compatibility <- vapply(matches[keep], .match_status, "")
    ord <- order(compatibility == "unknown")
    specs <- specs[keep][ord]
    compatibility <- compatibility[ord]
  }
  check <- function(spec, mode) {
    caps <- spec[["method"]]$capabilities
    keys <- names(filters)
    if (mode == "missing") return(paste(setdiff(keys, names(caps)), collapse = ", "))
    wrong <- Filter(function(key) !identical(caps[[key]], filters[[key]]),
                    intersect(keys, names(caps)))
    paste(vapply(wrong, function(key) paste0(key, "=", caps[[key]]), ""), collapse = ", ")
  }
  missing <- vapply(specs, check, "", mode = "missing")
  conflicts <- vapply(specs, check, "", mode = "conflicts")
  exact <- !nzchar(missing) & !nzchar(conflicts)
  out <- data.frame(operation = vapply(specs, function(x) x$op_name, ""),
                    title = vapply(specs, function(x) paste(x$title, collapse = " "), ""),
                    row.names = NULL)
  if (!is.null(from)) out$compatibility <- unname(compatibility)
  if (include_deprecated) out$deprecated <- vapply(specs, .deprecated_op, logical(1))
  if (explain) {
    out$exact <- exact
    out$undeclared <- missing
    out$conflicts <- conflicts
    out <- out[order(!exact, nzchar(conflicts)), , drop = FALSE]
  } else {
    out <- out[exact, , drop = FALSE]
    if (length(filters) && !nrow(out))
      message("No exact capability match. Try explain = TRUE to inspect conflicts and missing declarations.")
  }
  rownames(out) <- NULL
  structure(.availability(ctx, out), class = c("scwb_search", "data.frame"))
}

# Keep the catalogue's relevance and capability ordering. Only the printed
# projection is bounded. An explicit column selection uses ordinary printing.
print.scwb_search <- function(x, ..., full = FALSE) {
  tab <- as.data.frame(x)
  if (full || !all(c("operation", "title", "namespace", "activate", "package", "active") %in% names(tab))) {
    print(tab, ...)
    return(invisible(x))
  }
  n <- nrow(tab)
  cat(sprintf("Showing %d of %d matching operations. Use print(..., full = TRUE) for all rows and columns.\n",
              min(n, 8L), n))
  if (n && !any(c("exact", "deprecated") %in% names(tab)) && !...length()) {
    preview <- utils::head(tab, 8L)
    state <- ifelse(preview$active, "active", "inactive")
    if ("compatibility" %in% names(preview)) state <- paste(state, preview$compatibility, sep = ", ")
    cat(sprintf("%s. %s [%s, %s] %s\n", rownames(preview), preview$operation,
                preview$package, state,
                preview$title), sep = "")
  } else if (n) {
    columns <- setdiff(names(tab), c("namespace", "activate"))
    print(utils::head(tab[columns], 8L), ...)
  }
  invisible(x)
}

.help_op <- function(spec, examples = list()) {
  example <- examples[[spec$op_name]]
  if (.deprecated_op(spec))
    cat("Deprecated. Replacement ", spec$method$capabilities$replacement, "\n", sep = "")
  cat(spec$op_name, "\n", spec$description, "\n", sep = "")
  pars <- .named(spec$params, vapply(spec$params, function(p) p$name, character(1)))
  for (key in .schema(spec)) {
    p <- pars[[key]]
    if (is.null(p)) p <- spec$inputs[[key]]
    if (is.null(p)) p <- spec$controls[[key]]
    type <- c(p$value_type, p$kind, p$type)[1L]
    flag <- if (isTRUE(p$required)) "required" else if ("default" %in% names(p))
      paste("default", paste(deparse(p$default), collapse = " ")) else "optional"
    choices <- if (length(p$choices)) paste0(" [", paste(p$choices, collapse = ", "), "]") else ""
    bounds <- c(if (length(p$min)) paste(">=", p$min),
                if (length(p$max)) paste("<=", p$max))
    if (length(bounds)) flag <- paste(c(flag, bounds), collapse = ", ")
    help <- p$help
    if (key == "cell_set" && !.text(help)) {
      help <- "Select the analysis population with all, core or a named set such as set:query."
      choices <- ""
    }
    cat("  ", key, " (", type, ", ", flag, ") ", help, choices, "\n", sep = "")
  }
  scientific <- spec[["scientific_arguments"]]
  if (length(scientific)) {
    cat("Scientific arguments\n")
    for (name in names(scientific)) {
      arg <- scientific[[name]]
      cat("  ", name, " (", arg$role, ", scope ", arg$scope,
          ", origin ", arg$origin, ") ", paste(arg$forms, collapse = " or "),
          "\n", sep = "")
    }
  }
  cat("Outputs\n")
  for (nm in names(spec$produces)) {
    out <- spec$produces[[nm]]
    detail <- if (.text(out$description)) paste0(" ", out$description) else ""
    cat("  $", nm, " (", out$primitive_kind, ", ", out$durability_role, ")", detail, "\n", sep = "")
    for (column in out[["columns"]]) {
      condition <- if (.text(column$when)) paste0(" [", column$when, "]") else ""
      cat("    ", column$name, " (", column$type, ") ", column$description,
          condition, "\n", sep = "")
    }
  }
  if (!is.null(spec[["method"]]))
    cat('Method details   wb$method("', spec$op_name, '")\n', sep = "")
  if (!is.null(example)) {
    if (length(example$arguments))
      cat("Choices in the example   ", paste(example$arguments, collapse = ", "), "\n", sep = "")
    cat("Example file   ", example$path, "\n", sep = "")
  }
  invisible(spec)
}

# Use declarations from the activated pack only. A compatible input type does
# not imply the same statistic, transformation or graph construction.
.method <- function(spec, format, section = NULL) {
  m <- spec[["method"]]
  if (is.null(m)) {
    if (format == "list") return(NULL)
    cat("No method declaration for ", spec$op_name, ". See wb$help() for the interface.\n", sep = "")
    return(invisible(NULL))
  }
  defaults <- Filter(function(p) "default" %in% names(p), spec$params)
  m$defaults <- .named(lapply(defaults, function(p) p$default),
                       vapply(defaults, function(p) p$name, character(1)))
  if (!is.null(section)) {
    if (!.text(section) || !section %in% c(names(m), "validation"))
      .abort("Select a method section from ", paste(unique(c(names(m), "validation")), collapse = ", "))
    if (section == "validation") return(.validation(spec, format))
    m <- m[section]
  }
  if (format == "list") return(m)
  cat(spec$op_name, "\n", sep = "")
  for (field in names(m)) {
    value <- m[[field]]
    if (field == "validation") {
      .validation(spec, "text")
      next
    }
    if (!length(value)) next
    if (field %in% c("capabilities", "defaults")) {
      entries <- vapply(value, function(x) paste(deparse(x), collapse = " "), character(1))
      value <- paste(names(value), entries, sep = "=", collapse = ", ")
    }
    cat(sprintf("  %-16s %s\n", field, value))
  }
  invisible(m)
}

.validation <- function(spec, format) {
  evidence <- spec[["method"]][["validation"]]
  if (format == "list") return(evidence)
  if (!length(evidence)) {
    cat("Validation unknown for ", spec$op_name, ". No evidence declared.\n", sep = "")
  } else {
    cat("Pack-reported validation for ", spec$op_name, "\n", sep = "")
    for (record in evidence) for (key in names(record))
      cat(sprintf("  %-16s %s\n", key, record[[key]]))
  }
  invisible(evidence)
}
