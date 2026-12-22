# Only advertise a declared table -> vector path. The table must pass core's
# producer and schema checks. The user supplies the axis and runs the converter.
.vector_target <- function(input, output) {
  if (!identical(output$primitive_kind, "cell_vector")) return(FALSE)
  select <- input$vector_selection
  contract <- input$vector_contract
  if (!is.null(select))
    return(.text(output$vector_role) &&
           output$vector_role %in% c(select$role, unlist(select$additional_roles, use.names = FALSE)) &&
           identical(select$value_kind, output$value_kind))
  if (!is.null(contract))
    return(identical(contract$role, "any") &&
           output$value_kind %in% unlist(contract$value_kinds, use.names = FALSE))
  # A plot accepts any cell vector. An unspecified operation role is unknown.
  is.null(input)
}

.conversion_hint <- function(ctx, refs, input = NULL) {
  if (!is.null(input) && !identical(input$kind, "cell_vector")) return(NULL)
  tables <- Filter(function(x) x$kind %in% c("obs_table", "feature_table"), refs)
  if (!length(tables) || !identical(ctx$registry, .registry())) return(NULL)
  hints <- character()
  for (op in .catalog_specs(ctx)) {
    if (.deprecated_op(op) || length(op$produces) != 1L ||
        !.vector_target(input, op$produces[[1L]])) next
    required <- Filter(function(p) isTRUE(p$required), op$inputs)
    table <- names(Filter(function(p) !is.null(p$table_contract), required))
    axis <- names(Filter(function(p) identical(p$kind, "space"), required))
    if (length(required) != 2L || length(table) != 1L || length(axis) != 1L ||
        any(vapply(op$params, function(p) isTRUE(p$required), logical(1)))) next
    candidates <- Filter(function(x) identical(required[[table]]$kind, x$kind), tables)
    if (!length(candidates)) next
    preview <- NULL
    activate <- ""
    if (!op$op_name %in% names(ctx$specs)) {
      preview <- .installed(ctx)$previews[[sub("::.*", "", op$op_name)]]
      if (is.null(preview$contracts[[op$op_name]])) next
      activate <- sprintf('Run wb$activate("%s") first. ', preview$package)
    } else if (is.null(op$source_pack)) next
    choice <- scworkbench::wb_client_compatibility(
      ctx$b, op$op_name, table, lapply(candidates, .native), session = ctx$s, preview = preview)
    if (!identical(choice$status, "unique")) next
    hints <- c(hints, paste0(activate, "Convert ", choice$selected, " explicitly with wb$ops$",
      sub("::", "$", op$op_name, fixed = TRUE), "(", table, " = ..., ", axis,
      " = ...)$", names(op$produces), ". ", required[[axis]]$help))
  }
  if (length(hints) == 1L) paste0("\n", hints)
}
