library(scwbClient)
catalog <- scwb_methods()
kinds <- vapply(scworkbench::wb_primitive_catalog_semantic()$primitives,
                function(x) x$primitive_kind, character(1))
stopifnot(setequal(kinds, catalog$kind), !anyDuplicated(catalog[c("kind","method")]),
          all(nzchar(catalog$description)), all(nzchar(catalog$method)),
          inherits(try(scwb_methods("spac"), silent = TRUE), "try-error"),
          !"cells" %in% scwb_methods("graph")$method)
# No open bundle or storage. Listing and extracting a getter must not read data.
ctx <- new.env(parent = emptyenv())
ctx$pid <- Sys.getpid()
ctx$closed <- FALSE
ctx$owner <- new.env()
ctx$s <- list(session_id = "s")
for (kind in kinds) {
  tab <- scwb_methods(kind)
  stopifnot(all(tab$kind == kind))
  for (state in c("staged", "retained", "unresolved")) {
    ctx$read_only <- state != "staged"
    ref <- scwbClient:::.ref(ctx, "s", "run", "out", kind, state, "op")
    states <- c("any state", if (state != "unresolved") "staged or retained",
                if (state == "staged") "writable staged" else state)
    expected <- tab$method[tab$availability %in% states]
    stopifnot(!anyDuplicated(ref$methods()), setequal(ref$methods(), expected))
    for (name in expected) stopifnot(is.function(do.call("$", list(ref, name))))
    if (state == "staged") {
      ctx$read_only <- TRUE
      stopifnot(!"keep" %in% ref$methods())
    }
  }
}
