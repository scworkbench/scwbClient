# Use a single inventory per request. Never read payloads to propose a call.
.inventory <- function(ctx) {
  staged <- .index(ctx, TRUE)
  saved <- .index(ctx, FALSE)
  saved <- saved[saved$state == "retained", , drop = FALSE]
  live <- list(space = scworkbench::wb_spaces(ctx$b)$space_id,
               matrix = scworkbench::wb_matrices(ctx$b)$matrix_id,
               artifact = scworkbench::wb_art_list(ctx$b)$artifact_id)
  life <- scworkbench::wb_entity_lifecycle(ctx$b)
  for (kind in names(live)) {
    old <- life$entity_id[life$entity_kind == kind & life$lifecycle_state != "current"]
    live[[kind]] <- setdiff(live[[kind]], old)
    saved <- saved[saved$storage != kind | saved$id %in% live[[kind]], , drop = FALSE]
  }
  known <- rbind(staged, saved)
  for (kind in c("matrix", "space")) {
    extra <- setdiff(live[[kind]], saved$id[saved$storage == kind])
    if (length(extra)) known <- rbind(known, data.frame(key = NA_character_, operation = NA_character_,
      output = NA_character_, kind = kind, state = "bundle", storage = kind, id = extra))
  }
  rownames(known) <- NULL
  known
}

.accepts <- function(kind, available) {
  if (!.text(kind)) return(rep(FALSE, length(available)))
  available == kind | (kind == "space" & available == "space_2d")
}

.inputs <- function(ctx, spec, known = .inventory(ctx)) {
  out <- list()
  for (n in names(spec$inputs)) {
    kind <- spec$inputs[[n]]$kind
    if (.text(kind)) out[[n]] <- known[.accepts(kind, known$kind),
      c("state", "operation", "key", "id"), drop = FALSE]
  }
  out
}

.required <- function(x) names(Filter(function(z) isTRUE(z$required), x))

# Normalize common spellings, and match words in any order. Titles and exact
# method names outrank incidental mentions in descriptions or parameter names.
.words <- function(x) {
  text <- tolower(paste(x, collapse = " "))
  text <- gsub("neighbour", "neighbor", text, fixed = TRUE)
  text <- gsub("normalis", "normaliz", text, fixed = TRUE)
  unique(strsplit(text, "[^[:alnum:]]+")[[1L]])
}

.score <- function(x, query) {
  if (!nzchar(trimws(query))) return(1)
  terms <- .words(query)
  terms <- terms[nzchar(terms) & !terms %in% c("a","an","the","for","of","to","by","with","and")]
  if (!length(terms)) return(0)
  # A few domain phrases in which the generic noun obscures the search term.
  if (length(terms) > 1L && any(terms %in% c("cluster","clustering","neighborhood","neighbors","neighbor")))
    terms <- setdiff(terms, c("cell", "cells"))
  if ("marker" %in% terms || "markers" %in% terms)
    terms <- setdiff(terms, c("gene", "genes"))
  if (all(c("chromatin","accessibility") %in% terms)) {
    terms <- setdiff(terms, "chromatin")
  }
  op <- sub("^.*::", "", x$op_name)
  method <- x[["method"]]
  high <- .words(c(op, x$title, x$intent))
  # Referenced functions are useful discovery terms even before activation.
  # Keep incidental prose below exact operation names and titles.
  algorithms <- .words(c(method$algorithm, method$references, method$capabilities))
  low <- .words(c(x$op_name, x$description, x[["method"]][["purpose"]], names(x$inputs), names(x$produces),
                  vapply(x$params, function(p) p$name, character(1))))
  hits <- vapply(terms, function(w) {
    if (w == "accessibility" && any(startsWith(c(high,low), "peak"))) return(2)
    if (w %in% .words(op)) return(10)
    if (any(startsWith(.words(op), w))) return(8)
    if (w %in% high) return(6)
    if (any(startsWith(high, w))) return(4)
    if (w %in% algorithms) return(3)
    if (any(startsWith(low, w))) return(2)
    if (any(grepl(w, c(high,low), fixed = TRUE))) return(1)
    0
  }, numeric(1))
  if (!all(hits > 0)) return(0)
  # Break lexical ties in favor of operations producing the requested value.
  # A search for "neighbor" should find the producer before a graph consumer.
  outputs <- .words(names(x$produces))
  produces <- any(c(terms, paste0(terms, "s")) %in% outputs)
  sum(hits) + 10 * (tolower(query) %in% c(op, x$op_name)) + 0.5 * produces
}

# Only check the supplied reference. Other inputs remain the analyst's choice.
# Never activate a pack merely to inspect its declared interface.
.direct_matches <- function(ctx, spec, from) {
  slots <- names(Filter(function(p) .accepts(p$kind, from$kind), spec$inputs))
  if (!length(slots)) return(NULL)
  inactive <- !spec$op_name %in% names(ctx$specs)
  preview <- if (inactive) .installed(ctx)$previews[[sub("::.*", "", spec$op_name)]]
  if ((inactive && is.null(preview$contracts)) || (!inactive && is.null(spec$source_pack))) {
    why <- if (inactive) "Activate pack to check contract" else "No pack preflight"
    return(data.frame(slot = slots, status = "unknown", reason = why))
  }
  candidate <- list(result = .compat_candidate(from))
  checks <- lapply(slots, function(slot) {
    args <- list(ctx$b, spec$op_name, slot, candidate, session = ctx$s)
    if (inactive) args$preview <- preview
    check <- do.call(scworkbench::wb_client_compatibility, args)$checks
    data.frame(slot = slot, status = check$status, reason = check$reason)
  })
  hits <- do.call(rbind, checks)
  hits[hits$status != "incompatible", , drop = FALSE]
}

.match_status <- function(hits) {
  if (any(hits$status == "compatible")) "compatible" else "unknown"
}

.suggest <- function(ctx, from, query, limit, scope) {
  .check_catalog(ctx)
  if (!is.character(query) || length(query) != 1L || is.na(query))
    .abort("Supply one search string.")
  if (!is.numeric(limit) || length(limit) != 1L || is.na(limit) ||
      limit < 1 || limit != floor(limit)) .abort("Use a positive integer limit or Inf.")
  if (!is.null(from)) from <- .resolve(ctx, from)
  known <- .inventory(ctx)
  rows <- lapply(.catalog_specs(ctx, scope), function(spec) {
    if (.deprecated_op(spec)) return(NULL)
    score <- .score(spec, query)
    if (!score) return(NULL)
    inputs <- spec$inputs
    required <- .required(inputs)
    hits <- if (!is.null(from)) .direct_matches(ctx, spec, from)
    match <- hits$slot
    if (!is.null(from) && !length(match)) return(NULL)
    available <- names(Filter(function(p) any(.accepts(p$kind, known$kind)), inputs))
    missing <- setdiff(required, available)
    params <- vapply(Filter(function(p) isTRUE(p$required), spec$params),
                     function(p) p$name, character(1))
    row <- data.frame(operation = spec$op_name, accepts = paste(match, collapse = ", "),
               missing_inputs = paste(missing, collapse = ", "),
               required_params = paste(params, collapse = ", "),
               outputs = paste(names(spec$produces), collapse = ", "),
               score = score, missing = length(missing), matched = length(intersect(required, match)),
               available = length(intersect(required, available)), nparams = length(params))
    if (!is.null(from)) {
      row$compatibility <- .match_status(hits)
      row$reason <- paste(hits$slot, hits$status, hits$reason, sep = " / ", collapse = " | ")
    }
    row
  })
  rows <- Filter(Negate(is.null), rows)
  if (!length(rows)) {
    empty <- data.frame(operation = character(), accepts = character(),
      missing_inputs = character(), required_params = character(), outputs = character())
    if (!is.null(from)) empty$compatibility <- empty$reason <- character()
    return(.availability(ctx, empty))
  }
  x <- do.call(rbind, unname(rows))
  uncertain <- if (is.null(from)) rep(FALSE, nrow(x)) else x$compatibility == "unknown"
  ord <- order(uncertain, -x$score, x$missing, -x$matched, x$nparams, x$available, x$operation)
  fields <- c("operation", "accepts", "missing_inputs", "required_params", "outputs",
              if (!is.null(from)) c("compatibility", "reason"))
  ans <- x[ord[seq_len(min(limit, nrow(x)))], fields, drop = FALSE]
  rownames(ans) <- NULL
  .availability(ctx, ans)
}

# Keep scientific input choices visible even to readers of call_text alone.
# Include related parameter declarations verbatim. Help text never changes
# argument selection, which comes from the interface and pack example index.
.input_notes <- function(spec) {
  notes <- character()
  for (key in names(spec$inputs)) {
    p <- spec$inputs[[key]]
    if (isTRUE(p$required) || !.text(p$kind) || !.text(p$help)) next
    notes <- c(notes, paste0(key, " = choose_", key, " (", p$kind, "). ", p$help))
    words <- strsplit(p$help, "[^[:alnum:]_]+")[[1L]]
    for (param in spec$params) {
      if (param$name %in% words && .text(param$help))
        notes <- c(notes, paste0(param$name, " = choose_", param$name,
                                 " (", param$type, "). ", param$help))
    }
  }
  unique(gsub("[[:space:]]+", " ", notes))
}

.guide <- function(ctx, operation, from, display = TRUE) {
  spec <- .find_op(ctx, operation)
  hits <- .inputs(ctx, spec)
  if (!is.null(from)) {
    from <- .resolve(ctx, from)
    slots <- .direct_matches(ctx, spec, from)$slot
    if (!length(slots)) .abort("No matching input contract for ", spec$op_name,
                               ". Inspect ref$next_ops() for alternatives.")
    if (length(slots) > 1L) .abort("Multiple matching inputs. Choose explicitly from ", paste(slots, collapse = ", "))
  } else slots <- character()
  info <- .availability(ctx, data.frame(operation = spec$op_name))
  example <- if (info$active) ctx$examples[[spec$op_name]] else .installed(ctx)$examples[[spec$op_name]]
  required <- unique(c(.required(spec$inputs), slots, example$arguments,
    vapply(Filter(function(p) isTRUE(p$required), spec$params), function(p) p$name, character(1))))
  parts <- strsplit(spec$op_name, "::", fixed = TRUE)[[1]]
  if (length(parts) == 1L) parts <- c("core", parts)
  target <- call("$", call("$", quote(wb$ops), as.name(parts[1])), as.name(parts[2]))
  args <- .named(lapply(required, function(n) {
    if (n %in% slots) return(as.call(list(quote(wb$get), from$key)))
    as.name(paste0("choose_", n))
  }), required)
  template <- as.call(c(list(target), args))
  call_text <- paste(deparse(template, width.cutoff = 90L), collapse = "\n")
  if (length(spec$produces)) {
    selectors <- vapply(names(spec$produces), function(n)
      deparse1(call("$", quote(result), as.name(n)), backtick = TRUE), character(1))
    call_text <- paste0("result <- ", call_text, "\n# Outputs: ", paste(selectors, collapse = ", "))
  }
  notes <- .input_notes(spec)
  if (all(c("cell_ids", "cell_set") %in% names(spec$controls)))
    notes <- c(notes, 'Use cell_ids = ids for explicit barcodes or cell_set = "name" for a registered set.')
  if (length(notes)) call_text <- paste(c(paste0("# ", notes), call_text), collapse = "\n")
  walkthrough <- NULL
  if (length(strsplit(spec$op_name, "::", fixed = TRUE)[[1]]) == 2L &&
      .text(info$package) && grepl("^[A-Za-z][A-Za-z0-9._]*$", info$package) &&
      grepl("^[A-Za-z][A-Za-z0-9_]*$", parts[2])) {
    path <- system.file("scworkbench", "guides", paste0(parts[2], ".md"), package = info$package)
    if (nzchar(path) && !dir.exists(path)) walkthrough <- path
  }
  result <- list(walkthrough = walkthrough, package = info$package, namespace = info$namespace,
                 active = info$active, activate = info$activate,
                 call = template, inputs = hits, interface = spec, example = example,
                 operation = spec$op_name, call_text = call_text, input_notes = notes,
                 required = required, outputs = spec$produces,
                 parameters = .named(spec$params, vapply(spec$params, function(p) p$name, character(1))))
  if (!display) return(result)
  .activation_hint(result)
  if (length(walkthrough)) cat("Pack guide  ", walkthrough, "\n", sep = "")
  cat("Call template (replace choose_* with your choices)\n",
      call_text, "\n", sep = "")
  if (length(hits)) {
    counts <- vapply(hits, nrow, integer(1))
    cat("Candidate counts by kind   ", paste(names(counts), counts, collapse = "   "), "\n", sep = "")
  }
  if (length(slots) && from$kind %in% c("space", "space_2d"))
    cat("Inspect this embedding with wb$plot(wb$get(", deparse(from$key), "))\n", sep = "")
  cat("Core validates actual compatibility at execution.\n")
  .help_op(spec, if (info$active) ctx$examples else .installed(ctx)$examples)
  invisible(result)
}

# Use the contract for required arguments. The template can additionally
# include choices recommended by a pack author for its example.
.compact_guide <- function(g) {
  .activation_hint(g)
  if (length(g$walkthrough)) cat("Pack guide  ", g$walkthrough, "\n", sep = "")
  spec <- g$interface
  emit <- function(label, values) {
    if (length(values)) cat(paste(strwrap(paste0(label, "  ", paste(values, collapse = ", ")),
      width = 94L, exdent = 2L), collapse = "\n"), "\n", sep = "")
  }
  cat(spec$op_name, "\n", sep = "")
  if (.deprecated_op(spec)) emit("Deprecated. Use", spec$method$capabilities$replacement)
  required <- defaults <- optional <- character()
  for (key in .schema(spec)) {
    entries <- list(spec$inputs[[key]], g$parameters[[key]], spec$controls[[key]])
    declared <- Filter(function(p) "default" %in% names(p), entries)
    if (any(vapply(entries, function(p) isTRUE(p$required), logical(1)))) {
      required <- c(required, key)
    } else if (length(declared)) {
      defaults <- c(defaults, paste0(key, "=", deparse1(declared[[1]]$default)))
    } else optional <- c(optional, key)
  }
  emit("Required", if (length(required)) required else "(none)")
  emit("Defaults", defaults)
  emit("Optional", optional)
  for (key in names(g$parameters)) {
    values <- g$parameters[[key]]$choices
    if (length(values)) emit(paste("Choices for", key), values)
  }
  if (length(g$walkthrough)) {
    intro <- readLines(g$walkthrough, n = 5L, warn = FALSE, encoding = "UTF-8")
    tip <- grep("^> Tip: ", intro, value = TRUE)
    if (length(tip)) emit("Tip", sub("^> Tip: ", "", tip[[1L]]))
  }
  cat(g$call_text, "\n", sep = "")
  for (name in names(g$outputs)) {
    columns <- g$outputs[[name]][["columns"]]
    if (length(columns)) {
      label <- if (g$outputs[[name]]$primitive_kind == "cell_vector_family")
        " long table columns" else " columns"
      conditional <- vapply(columns, function(z) !is.null(z$when), logical(1))
      emit(paste0("$", name, label), ifelse(conditional, paste0(names(columns), "?"), names(columns)))
    }
  }
  if (any(vapply(g$outputs, function(out)
      any(vapply(out[["columns"]], function(z) !is.null(z$when), logical(1))), logical(1))))
    cat("? Conditional field. See the full guide for presence and naming rules.\n")
  m <- spec[["method"]]
  emit("Algorithm", m$algorithm)
  emit("Definition", m$definition)
  if (!length(c(m$algorithm, m$definition)))
    emit("Description", spec$description)
  invisible(g)
}

print.scwb_next_ops <- function(x, ..., full = FALSE) {
  tab <- as.data.frame(x)
  if (full || ...length() || !nrow(tab) ||
      !all(c("operation", "compatibility", "active", "accepts", "outputs", "missing_inputs") %in% names(tab))) {
    print(tab, ...)
    return(invisible(x))
  }
  cat("Input matches. Other inputs checked by kind only. Use print(..., full = TRUE) for reasons.\n")
  cat(sprintf("%s [%s%s] %s -> %s%s\n", tab$operation, tab$compatibility,
              ifelse(tab$active, "", ", inactive"), tab$accepts, tab$outputs,
              ifelse(nzchar(tab$missing_inputs), paste0(" | missing ", tab$missing_inputs), "")), sep = "")
  invisible(x)
}
