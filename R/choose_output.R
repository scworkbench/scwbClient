# The client owns reference lifecycle and display. Core owns all matching rules.
.compat_candidate <- function(x) {
  if (x$storage %in% c("matrix", "space"))
    return(scworkbench::wb_ref_entity(x$storage, x$id))
  .native(x)
}

.choose_output <- function(ctx, spec, slot, outputs, expr) {
  label <- paste0(spec$op_name, " argument ", slot)
  input <- spec$inputs[[slot]]
  if (is.null(input) || is.null(spec$source_pack))
    .abort(label, " has no automatic output selection. Select a single named output for a ",
           "primitive input or supply the required parameter value. See wb$guide(\"", spec$op_name, "\").")

  refs <- as.list(outputs)
  if (!length(refs) || is.null(names(refs)) || anyNA(names(refs)) ||
      any(!nzchar(names(refs))) || anyDuplicated(names(refs)))
    .abort(label, " needs uniquely named outputs.")
  # Retained spaces and matrices normally travel as bare IDs. Preserve their
  # kind for preflight only. Never drop unavailable or foreign siblings.
  resolved <- lapply(refs, function(ref) .resolve(ctx, ref))
  candidates <- lapply(resolved, .compat_candidate)
  choice <- scworkbench::wb_client_compatibility(
    ctx$b, spec$op_name, slot, candidates, session = ctx$s)
  if (identical(choice$status, "unique")) return(refs[[choice$selected]])

  checks <- choice$checks
  var <- if (is.symbol(expr)) deparse1(expr, backtick = TRUE) else "outputs"
  examples <- paste0(slot, " = ", var, "[[", encodeString(checks$candidate, quote = '"'), "]]")
  lines <- paste0("  ", checks$candidate, "  ", checks$status, " (", checks$reason, ")")
  ok <- checks$status == "compatible"
  lines[ok] <- paste0(lines[ok], "  ", examples[ok])
  contract <- input$table_contract
  required <- if (is.null(contract)) {
    paste0("Requires ", input$kind, ".")
  } else {
    columns <- paste0(names(contract$columns), " (", unlist(contract$columns, use.names = FALSE), ")")
    paste0("Requires ", contract$type, " with ", paste(columns, collapse = ", "), ".")
  }
  hint <- if (choice$status == "incompatible") {
    paste0("Supply a different result matching the required input.",
           .conversion_hint(ctx, resolved, input))
  } else {
    paste0(if (!is.symbol(expr)) "Assign the collection to outputs first. ",
           "Select one suitable reference explicitly. Runtime checks still apply.")
  }
  stop(errorCondition(paste(c(paste(label, "selection is", choice$status), required, lines, hint), collapse = "\n"),
                      class = "scwb_selection_error", operation = spec$op_name,
                      input = slot, status = choice$status, required = if (is.null(contract)) input else contract, checks = checks))
}
