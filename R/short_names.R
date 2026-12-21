# Reuse the generated functions, including their activation generation and
# exact named-argument checks. A namespace always owns its top-level name.
.bind_short_names <- function(ops) {
  namespaces <- ls(ops, all.names = TRUE)
  members <- lapply(namespaces, function(ns) ls(ops[[ns]], all.names = TRUE))
  owners <- split(rep(namespaces, lengths(members)), unlist(members, use.names = FALSE))
  for (name in setdiff(names(owners), namespaces)) {
    packs <- owners[[name]]
    ops[[name]] <- if (length(packs) == 1L) ops[[packs]][[name]] else
      .ambiguous_call(name, packs)
  }
  invisible(ops)
}

.ambiguous_call <- function(name, packs) {
  force(name)
  force(packs)
  function(...) {
    choices <- paste0("wb$ops$", packs, "$", name)
    stop(errorCondition(paste0("Ambiguous operation ", name, ". Choose ",
      paste(choices, collapse = " or "), "."), class = "scwb_ambiguous_operation",
      candidates = paste0(packs, "::", name), call = NULL))
  }
}
