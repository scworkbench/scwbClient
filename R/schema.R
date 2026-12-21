# Describe public access paths without requiring a bundle or activated packs.
scwb_schema <- function(method = NULL) {
  kinds <- c("obs_table", "feature_table", "cell_vector", "cell_vector_family",
             "space", "space_2d", "matrix", "path_2d_family", "space_path_family",
             "relation_family", "model_ref", "graph")
  schemas <- list(
    decision = list(
      capsule_id = "character", supersedes = "character or NA",
      superseded_by = "character or NA",
      fields = list(evidence_keys = "named list of retained keys indexed by input_name"),
      inputs = list(type = "data.frame", order = "input_order (one-based)",
        columns = c(input_order = "integer", input_name = "character",
          entity_kind = "character", entity_id = "character", content_sha256 = "character",
          content_identity_scheme = "character", observed_identity_json = "character"))),
    history = list(without_ref = "data.frame", run = list(params = "operation parameter list")),
    keep = list(type = "scwb_outputs", elements = "retained scwb_ref",
                key = "saved[[alias]]$key"),
    edges = list(type = "data.frame", columns = c(edge_id = "character",
      source = "character", target = "character", direction = "character"),
      additional = "recorded edge attributes"),
    data = stats::setNames(vapply(kinds, .result_format, character(1)), kinds))
  if (is.null(method)) return(schemas)
  if (!.text(method) || !method %in% names(schemas))
    .abort("Choose a client method from ", paste(names(schemas), collapse = ", "), ".")
  schemas[[method]]
}
