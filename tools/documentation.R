# Integration check for the documentation-enabled distribution, run with Rscript.
library(scwbClient)
library(scworkbench)
packs <- c("scwbRepresentation", "scwbLatent", "scwbNetworks", "scwbRNA", "scwbStatistics",
           "scwbTrajectory", "scwbATAC", "scwbGenePrograms", "scwbReferenceMap")
path <- tempfile()
b <- wb_init_bundle(path)
ids <- paste0("c", 1:20)
invisible(wb_define_cells(b, ids))
m <- matrix(as.double(1:40), 2, dimnames = list(c("signal", "control"), ids))
invisible(wb_attach_matrix(b, "counts", m, feature_type = "gene", cell_ids = ids))
wb_close_bundle(b)
wb <- scwb_open(path, packs = packs)
# Import adapters have a separate client surface and no ordinary call template.
operations <- wb$search(scope = "active", include_deprecated = TRUE)$operation
adapters <- names(wb$import_adapters())
stopifnot(!length(intersect(operations, adapters)),
          setequal(c(operations, adapters), wb_list_ops()))
directory <- Sys.getenv("SCWB_HELP_CAPTURE")
if (nzchar(directory)) dir.create(directory, recursive = TRUE, showWarnings = FALSE)
for (op in operations) {
  lines <- capture.output(spec <- wb$help(op))
  template <- capture.output(g <- wb$guide(op))
  if (nzchar(directory)) writeLines(template, file.path(directory, paste0(gsub("::", "--", op), ".txt")))
  stopifnot(identical(g$interface, spec), is.call(g$call))
  if (!grepl("::", op, fixed = TRUE)) next
  stopifnot(file.exists(g$example$path), all(g$example$arguments %in% names(as.list(g$call))))
  for (out in spec$produces)
    stopifnot(nzchar(out$description), any(grepl(out$description, lines, fixed = TRUE)))
  # Scientific roles can repeat a parameter name in a separate section.
  arguments <- lines[seq_len(min(which(lines %in% c("Scientific arguments", "Outputs"))) - 1L)]
  for (p in spec$params) {
    line <- arguments[startsWith(arguments, paste0("  ", p$name, " ("))]
    stopifnot(length(line) == 1L, grepl(p$help, line, fixed = TRUE))
    if (length(p$min)) stopifnot(grepl(paste(">=", p$min), line, fixed = TRUE))
    if (length(p$max)) stopifnot(grepl(paste("<=", p$max), line, fixed = TRUE))
  }
}
message("PASS ", length(operations), " interfaces and templates")
guide <- wb$guide("de_wilcox")
stopifnot(all(c("matrix", "group_a", "group_b") %in% names(as.list(guide$call))))
choose_matrix <- "counts"
choose_group_a <- ids[1:10]
choose_group_b <- ids[11:20]
de <- eval(guide$call)
stopifnot(!is.null(de$de_table))
wb$close()
message("PASS Wilcoxon call using only choices from the template")
