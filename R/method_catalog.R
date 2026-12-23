# The core catalogue enumerates kinds. A new kind must explicitly opt in to
# a client interface before we can promise complete coverage.
.method_group <- function(kind) {
  switch(kind,
    matrix = , space = , space_2d = , cell_vector = , feature_table = , obs_table = "basic",
    cell_vector_family = , relation_family = , path_2d_family = ,
    space_path_family = , model_ref = "family",
    graph = "graph",
    .abort("No client method specification for primitive ", kind, "."))
}

.intrinsic_methods <- function(ctx, ref) {
  switch(.method_group(ref$kind),
    basic = .basic_methods(ctx, ref),
    family = .family_methods(ctx, ref),
    graph = .graph_methods(ctx, ref))
}

.method_rows <- function(entry) {
  kind <- entry$primitive_kind
  intrinsic <- switch(.method_group(kind),
    basic = .basic_spec(kind), family = .family_spec(kind), graph = .graph_spec(kind))
  shared <- c(methods = "List method names available on this reference.",
              next_ops = "Find operations accepting this reference and inspect input contracts.",
              history = "Inspect the producing run and provenance.",
              ancestry = "Trace retained computational dependencies in dependency order.",
              descendants = "List downstream runs, their outputs and linked capsules.",
              describe = "Identify the result, key, format and state.",
              preview = if (kind %in% c("model_ref", "graph")) "Describe this result." else
                "Preview the first entries (n defaults to 6).",
              keep = "Publish this result and required companions. Ends the staging session.",
              certificate = "Read the core provenance certificate.")
  if (kind != "model_ref")
    shared["data"] <- paste0("Read the result as ", .result_format(kind), ".")
  if (kind == "graph") shared["edges"] <- "Read the edge table. Isolated nodes appear in nodes()."
  description <- c(shared, intrinsic)
  method <- names(description)
  available <- rep("staged or retained", length(method))
  available[method %in% c("history", "methods")] <- "any state"
  available[method == "keep"] <- "writable staged"
  available[method %in% c("certificate", "ancestry", "descendants")] <- "retained"
  if (kind == "graph") available[method %in% c("edges", "data", names(intrinsic))] <- "retained"
  data.frame(kind = kind, method = method, availability = available,
             description = unname(description), stringsAsFactors = FALSE)
}

scwb_methods <- function(kind = NULL) {
  entries <- scworkbench::wb_primitive_catalog_semantic()$primitives
  kinds <- vapply(entries, function(entry) entry$primitive_kind, character(1))
  if (!is.null(kind)) {
    if (!.text(kind) || !kind %in% kinds)
      .abort("Choose one primitive kind from ", paste(kinds, collapse = ", "), ".")
    entries <- entries[kinds == kind]
  }
  out <- do.call(rbind, lapply(entries, .method_rows))
  rownames(out) <- NULL
  out
}
