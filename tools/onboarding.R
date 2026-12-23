# Run from the scwbClient checkout with trusted guide sources and the full R stack.
# Each example executes in a clean R process with a private working directory.
args <- commandArgs(TRUE)
guides <- if (length(args)) normalizePath(args[1], mustWork = TRUE) else
  system.file("onboarding", package = "scworkbench", mustWork = TRUE)
blocks <- function(path) {
  lines <- readLines(path, warn = FALSE)
  starts <- grep("^```r$", lines)
  ends <- grep("^```$", lines)
  lapply(starts, function(i) lines[seq.int(i + 1L, min(ends[ends > i]) - 1L)])
}
run <- function(name, lines, dir) {
  script <- file.path(dir, paste0(name, ".R"))
  writeLines(lines, script)
  old <- setwd(dir)
  on.exit(setwd(old))
  status <- system2(file.path(R.home("bin"), "Rscript"), c("--vanilla", shQuote(script)))
  if (status != 0L) stop(name, " failed")
  message("PASS ", name)
}
root <- tempfile("guides-")
dir.create(root)
for (name in c("FIRST_ANALYSIS", "RNA_MAP_TUTORIAL")) {
  doc <- if (name == "RNA_MAP_TUTORIAL")
    system.file("scworkbench","guides","matrix_log_normalize.md",package="scwbRNA",mustWork=TRUE)
  else file.path(guides, paste0(name, ".md"))
  text <- unlist(blocks(doc))
  stopifnot(length(text) > 10L)
  run(name, text, root)
}
maps <- list.files(root, pattern = "-maps[.]pdf$")
stopifnot(length(maps) == 1L, file.size(file.path(root, maps)) > 0L)
stopifnot(file.rename(file.path(root, sub("-maps[.]pdf$", "", maps)),
                      file.path(root, "example.bundle")))
intro <- blocks(file.path(guides, "AGENT_OPERATOR_GUIDE.md"))[[1]]
stopifnot(any(grepl("scwbClient::scwb_open", intro, fixed = TRUE)))
run("inspect", c(intro, "stopifnot(is.call(guide$call))"), root)
# Check the printed handoff in two separate R processes.
primitive_dir <- tempfile("primitive-guides-")
dir.create(primitive_dir)
run("core_stage", blocks(file.path(guides, "PRIMITIVES.md"))[[1]], primitive_dir)
run("core_reopen", blocks(file.path(guides, "PRIMITIVES.md"))[[2]], primitive_dir)
primitive_dir <- tempfile("pack-guides-")
dir.create(primitive_dir)
steps <- blocks(system.file("scworkbench","guides","umap_fit.md",package="scwbRepresentation",mustWork=TRUE))
stopifnot(length(steps) == 2L)
run("primitive_fit", steps[[1]], primitive_dir)
run("primitive_reopen", c(steps[[2]],
  'stopifnot(nrow(xy) == ncol(SeuratObject::pbmc_small), nzchar(kept$map$key))'), primitive_dir)
demo <- tempfile("client-readme-")
dir.create(demo)
setup <- c('b <- scworkbench::wb_init_bundle("example.bundle")',
  'set.seed(352)', 'cells <- paste0("c", 1:100)',
  'genes <- c("Cd19", "Pax5", "Kit", "Flt3", paste0("G", 5:50))',
  'scworkbench::wb_define_cells(b, cells)',
  'm <- matrix(rpois(5000, 3), 50, dimnames = list(genes, cells))',
  'scworkbench::wb_attach_matrix(b, "rna", m, feature_type = "gene")',
  'scworkbench::wb_close_bundle(b)')
# Bind snippets to their heading. A stand-alone example at the top or
# bottom must not change the order of the continuous analysis.
examples <- blocks("README.md")
readme <- readLines("README.md")
heads <- grep("^##+ ", readme)
sections <- sub("^##+ ", "", readme[heads[findInterval(grep("^```r$", readme), heads)]])
stopifnot(length(sections) == length(examples))
section <- function(title) {
  parts <- examples[sections == title]
  if (!length(parts)) stop("Missing example under ", title)
  unlist(parts, use.names = FALSE)
}
for (example in examples) invisible(parse(text = example))
read_parts <- examples[sections == "Read a result"]
stopifnot(length(read_parts) == 2L, any(grepl("projection$curves", read_parts[[2]], fixed = TRUE)))
curve_dir <- tempfile("client-curves-")
dir.create(curve_dir)
run("trajectory", c(readLines("tools/curve_data.R"),
  'wb <- scwb_open(path, read_only = TRUE)', 'projection <- wb$reopen(keys)',
  read_parts[[2]], 'stopifnot(nrow(curves) == 80L)', 'wb$close()'), curve_dir)
run("fit", c(setup, section("Fit a map"),
  section("Register a custom figure, table or report"),
  section("Record why a result was chosen"), section("Read evidence in recorded order"),
  section("Review possible changes to decision evidence"), read_parts[[1]],
  section("Inspect return shapes"), section("Find a next step and inspect the map"),
  section("Verify the saved bundle"), section("Prepare a copy for a recipient")), demo)
stopifnot(file.size(file.path(demo, "coordinates.tsv.gz")) > 0L)
run("read", section("Continue in another R process"), demo)
run("guide", section("Inspecting an operation before running it"), demo)
run("history", c('path <- "example.bundle"', section("Recovery hints for R scripts"),
  'key <- unname(readRDS("map-keys.rds")[[1L]])',
  section("How was a result produced?"), section("What depends on a result?"),
  'wb$close()'), demo)
# The subsequent adoption snippet requires a real fit and a reviewed choice.
imports <- examples[sections == "Import a trusted Seurat object"]
stopifnot(length(imports) == 2L)
run("import", c('counts <- matrix(1:24, 4L, dimnames = list(letters[1:4], LETTERS[1:6]))',
  'saveRDS(SeuratObject::CreateSeuratObject(counts), "analysis.rds")', imports[[1]]), demo)

# Exercise the entire decision history on one temporary bundle.
decision_steps <- blocks(file.path(guides, "DECISION_EXAMPLES.md"))
stopifnot(length(decision_steps) == 4L)
run("decision_examples", unlist(decision_steps), root)

# A fresh process per task. Read from the installed core by default.
tasks <- tempfile("task-guides-")
dir.create(tasks)
for (name in c("METADATA_IMPORT", "IMPORT_DATA", "CONTINUE_ANALYSIS",
               "ANALYSIS_WORKFLOW", "DISCOVERY", "RESULTS", "PACK_DEVELOPMENT")) {
  snippets <- blocks(file.path(guides, paste0(name, ".md")))
  if (name == "DISCOVERY") {
    # "Continue from a result" assumes a live reference from another analysis.
    stopifnot(length(snippets) == 3L, any(grepl("ref$next_ops", snippets[[3]], fixed = TRUE)))
    snippets[[3]] <- c('wb <- scwbClient::scwb_open("labels.bundle", read_only = TRUE)',
                       'ref <- wb$reopen(readRDS("labels-key.rds"))',
                       snippets[[3]], 'wb$close()')
  }
  text <- unlist(snippets)
  stopifnot(length(text) > 0L)
  run(name, text, tasks)
}
stopifnot(file.size(file.path(tasks, "labels.tsv")) > 0)
run("leave_checkpoint", c(
  'wb <- scwbClient::scwb_open("labels.bundle")',
  'out <- wb$ops$core$metadata_cell_vector(source_column="group", vector_name="second")',
  'wb$close()'), tasks)
recovery <- blocks(file.path(guides, "SESSION_RECOVERY.md"))
stopifnot(length(recovery) == 4L)
# The retained-fit branch starts with an existing fit. Exercise its selectors
# on PCA outputs in a private bundle so CPU-only installations can run it.
restart <- tempfile("restart-")
dir.create(restart)
run("restart_save", c(setup,
  'wb <- scwbClient::scwb_open("example.bundle", packs="scwbRepresentation")',
  'fit <- wb$ops$pca_fit(matrix="rna", n_components=4L, seed=2L)',
  recovery[[2]]), restart)
run("restart_read", recovery[[3]], restart)
run("recover", c(recovery[[1]], recovery[[4]]), tasks)
