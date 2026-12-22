# Respect library search order, including packages shadowing a pack.
.pack_roots <- function(active) {
  roots <- unlist(lapply(.libPaths(), list.dirs, recursive = FALSE), use.names = FALSE)
  roots <- roots[!duplicated(basename(roots))]
  paths <- roots[file.exists(file.path(roots, "scworkbench", "operation-pack.json"))]
  paths[!basename(paths) %in% active$package]
}

# Index only names for activation. Core validates each selected manifest
# before loading its namespace. Do not construct every installed interface.
.pack_names <- function(active) {
  paths <- .pack_roots(active)
  ns <- vapply(paths, function(root) {
    manifest <- tryCatch(jsonlite::read_json(file.path(root, "scworkbench", "operation-pack.json")),
                         error = function(e) NULL)
    if (is.list(manifest) && .text(manifest[["namespace"]])) manifest[["namespace"]] else NA_character_
  }, "", USE.NAMES = FALSE)
  installed <- data.frame(namespace = ns, package = basename(paths))
  rbind(active[, c("namespace", "package")], installed[!is.na(ns), , drop = FALSE])
}

.installed <- function(ctx) {
  if (!is.null(ctx$installed)) return(ctx$installed)
  packs <- lapply(.pack_roots(ctx$registry), function(root) {
    pkg <- basename(root)
    tryCatch({
      record <- scworkbench::wb_operation_pack_validate(pkg, lib.loc = dirname(root),
                                                       manifest_only = TRUE)
      adoption <- vapply(record$contracts, function(op)
        length(op$supported_external_state_adoptions) > 0L, logical(1))
      record$interfaces <- record$interfaces[!names(record$interfaces) %in% names(adoption)[adoption]]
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
  ctx$installed <- list(registry = registry, specs = specs, previews = stats::setNames(packs, ns[!blocked]),
                        examples = .example_index(registry, specs))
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
  namespace <- sub("::.*", "", x$operation)
  core <- !grepl("::", x$operation, fixed = TRUE)
  namespace[core] <- "core"
  package <- registry$package[match(namespace, registry$namespace)]
  package[core] <- "scworkbench"
  x$package <- package
  x$namespace <- namespace
  x$active <- active
  x$activate <- rep(NA_character_, nrow(x))
  if (any(!active)) x$activate[!active] <- sprintf('wb$activate("%s")', package[!active])
  x
}

.activation_hint <- function(g) {
  cat("Package  ", g$package, "    Namespace  ", g$namespace, "\n", sep = "")
  if (identical(g$active, FALSE)) cat("Installed declaration. Before execution run ", g$activate, "\n", sep = "")
}
