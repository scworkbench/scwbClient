# Scan visible library paths once per catalog generation. Read declarations only.
.installed <- function(ctx) {
  if (!is.null(ctx$installed)) return(ctx$installed)
  roots <- unlist(lapply(.libPaths(), list.dirs, recursive = FALSE), use.names = FALSE)
  roots <- roots[!duplicated(basename(roots))]
  paths <- roots[file.exists(file.path(roots, "scworkbench", "operation-pack.json"))]
  paths <- paths[!basename(paths) %in% ctx$registry$package]
  packs <- lapply(paths, function(root) {
    pkg <- basename(root)
    tryCatch({
      record <- scworkbench::wb_operation_pack_validate(pkg, lib.loc = dirname(root),
                                                       manifest_only = TRUE)
      for (spec in record$interfaces) .schema(spec)
      record
    }, error = function(e) {
      warning("Cannot preview ", pkg, ". ", conditionMessage(e), call. = FALSE)
      NULL
    })
  })
  packs <- Filter(Negate(is.null), packs)
  ns <- vapply(packs, function(p) p$namespace, "")
  blocked <- ns %in% ctx$registry$namespace | duplicated(ns) | duplicated(ns, fromLast = TRUE)
  if (any(blocked))
    warning("Cannot preview conflicting installed pack namespaces: ",
            paste(unique(ns[blocked]), collapse = ", "), call. = FALSE)
  packs <- packs[!blocked]
  registry <- data.frame(namespace = ns[!blocked], package = vapply(packs, function(p) p$package, ""))
  specs <- do.call(c, lapply(packs, function(p) p$interfaces))
  ctx$installed <- list(registry = registry, specs = specs, examples = .example_index(registry, specs))
  ctx$installed
}

.catalog_specs <- function(ctx, scope = "all") {
  if (scope == "active") return(ctx$specs)
  c(ctx$specs, .installed(ctx)$specs)
}

.availability <- function(ctx, x) {
  active <- x$operation %in% names(ctx$specs)
  registry <- ctx$registry[,c("namespace","package")]
  if (any(!active)) registry <- rbind(registry, .installed(ctx)$registry)
  package <- registry$package[match(sub("::.*", "", x$operation), registry$namespace)]
  package[active & !grepl("::", x$operation, fixed = TRUE)] <- "scworkbench"
  x$package <- package
  x$active <- active
  x$activate <- rep(NA_character_, nrow(x))
  if (any(!active)) x$activate[!active] <- sprintf('wb$activate("%s")', package[!active])
  x
}

.activation_hint <- function(g) {
  if (identical(g$active, FALSE)) cat("Installed declaration. Before execution run ", g$activate, "\n", sep = "")
}
