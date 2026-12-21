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
examples <- blocks("README.md")
# The trajectory snippet has its own inputs and client. Run it on actual
# projected curves from the dedicated retained-curve fixture.
curve <- which(vapply(examples, function(x) any(grepl("projection$curves", x, fixed = TRUE)), logical(1)))
stopifnot(length(curve) == 1L)
curve_dir <- tempfile("client-curves-")
dir.create(curve_dir)
run("trajectory", c(readLines("tools/curve_data.R"),
  'wb <- scwb_open(path, read_only = TRUE)', 'projection <- wb$reopen(keys)',
  examples[[curve]], 'stopifnot(nrow(curves) == 80L)', 'wb$close()'), curve_dir)
examples <- examples[-curve]
# The two standalone sessions follow the continuous fit and export example.
n <- length(examples)
stopifnot(n >= 3L, any(grepl("wb$export(", unlist(examples), fixed = TRUE)))
run("fit", c(setup, unlist(examples[seq_len(n - 2L)])), demo)
stopifnot(file.size(file.path(demo, "coordinates.tsv.gz")) > 0L)
run("read", examples[[n - 1L]], demo)
run("guide", examples[[n]], demo)

# Exercise the entire decision history on one temporary bundle.
decision_steps <- blocks(file.path(guides, "DECISION_EXAMPLES.md"))
stopifnot(length(decision_steps) == 4L)
run("decision_examples", unlist(decision_steps), root)

# A fresh process per task. Read from the installed core by default.
tasks <- tempfile("task-guides-")
dir.create(tasks)
for (name in c("METADATA_IMPORT", "IMPORT_DATA", "CONTINUE_ANALYSIS", "DISCOVERY",
               "ANALYSIS_WORKFLOW", "RESULTS", "PACK_DEVELOPMENT")) {
  text <- unlist(blocks(file.path(guides, paste0(name, ".md"))))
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
