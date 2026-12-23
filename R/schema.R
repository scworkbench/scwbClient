# Describe public access paths without requiring a bundle or activated packs.
scwb_schema <- function(method = NULL) {
  entries <- scworkbench::wb_primitive_catalog_semantic()$primitives
  kinds <- vapply(entries, function(entry) entry$primitive_kind, character(1))
  schemas <- list(
    decision = list(
      capsule_id = "character", supersedes = "character or NA",
      superseded_by = "character or NA",
      evidence = "named list indexed by input_name, each value a retained scwb_ref or NULL",
      fields = list(evidence_keys = "named list of retained keys indexed by input_name"),
      inputs = list(type = "data.frame", order = "input_order (one-based)",
        columns = c(input_order = "integer", input_name = "character",
          entity_kind = "character", entity_id = "character", content_sha256 = "character",
          content_identity_scheme = "character", observed_identity_json = "character"))),
    history = list(without_ref = "data.frame", run = list(params = "operation parameter list")),
    ancestry = list(key = "retained key", steps = "dependency-ordered data.frame",
      details = "run records in step order", nodes = "data.frame", edges = "computational edges",
      sources = "root input nodes", chronology = "steps sorted by recorded time"),
    descendants = list(key = "retained key", steps = "downstream runs in dependency order",
      details = "run records in step order", nodes = "root and reachable nodes",
      edges = "computational edges", chronology = "steps sorted by recorded time",
      capsules = "direct evidence links from root or descendants to registered capsules"),
    keep = list(type = "scwb_outputs", elements = "retained scwb_ref",
                key = "saved[[alias]]$key",
                single_bare = "retained scwb_ref (saved$key) when .include is omitted"),
    edges = list(type = "data.frame", columns = c(edge_id = "character",
      source = "character", target = "character", direction = "character"),
      additional = "recorded edge attributes"),
    data = stats::setNames(vapply(kinds, .result_format, character(1)), kinds))
  if (is.null(method)) return(schemas)
  if (!.text(method) || !method %in% names(schemas))
    .abort("Choose a client method from ", paste(names(schemas), collapse = ", "), ".")
  schemas[[method]]
}
