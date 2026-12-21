# The installed core package owns the guides. Resolve only published topics.
scwb_help <- function(topic = "start") {
  pages <- c(start = "START_HERE", import = "IMPORT_DATA", metadata = "METADATA_IMPORT",
    continue = "CONTINUE_ANALYSIS", sessions = "SESSION_RECOVERY",
    primitives = "PRIMITIVES", workflow = "ANALYSIS_WORKFLOW", discovery = "DISCOVERY", results = "RESULTS",
    external_analysis = "EXTERNAL_ANALYSIS", record = "SCIENTIFIC_RECORD",
    decisions = "ANALYSIS_CAPSULES", decision_examples = "DECISION_EXAMPLES",
    packs = "PACK_DEVELOPMENT", tutorial = "RNA_MAP_TUTORIAL", reference = "README")
  if (!is.character(topic) || length(topic) != 1L || is.na(topic) ||
      !topic %in% names(pages))
    stop("Choose one help topic from ", paste(names(pages), collapse = ", "), ".",
         call. = FALSE)
  path <- system.file("onboarding", paste0(pages[[topic]], ".md"), package = "scworkbench")
  if (!nzchar(path))
    stop("This scworkbench installation lacks the requested guide. ",
         "Update core or check system.file('onboarding', package = 'scworkbench').",
         call. = FALSE)
  cat(readLines(path, encoding = "UTF-8", warn = FALSE), sep = "\n")
  invisible(path)
}
