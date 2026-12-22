.import_adapters <- function(packages) {
  # Keep ordinary discovery usable on releases before the intake SDK.
  if (!length(packages) || !"wb_external_adapters" %in% getNamespaceExports("scworkbench"))
    return(list())
  scworkbench::wb_external_adapters(packages)
}

.import_writer <- function(ctx) {
  .writable(ctx)
  if (!is.null(ctx$s)) .abort("Finish the active session before importing or adopting.")
}

.seurat_base <- function(view) {
  if (!requireNamespace("SeuratObject", quietly = TRUE, versionCheck = list(op = ">=", version = "5.0.0")))
    .abort("Install SeuratObject 5 or later for Seurat import.")
  if (!inherits(view, "Seurat")) .abort("Supply a Seurat object or trusted Seurat RDS.")
  cells <- colnames(view)
  md <- view[[]]
  if (!identical(rownames(md), cells)) .abort("Seurat metadata and cell axis disagree.")
  if ("cell_id" %in% names(md)) {
    if (!identical(as.character(md$cell_id), cells)) .abort("Conflicting cell_id metadata.")
    md$cell_id <- NULL
  }
  assays <- SeuratObject::Assays(view)
  matrices <- lapply(assays, function(id) {
    assay <- view[[id]]
    if (!"counts" %in% SeuratObject::Layers(assay, search = NA))
      .abort("Expected one counts layer in assay ", id, ". Use import_source with explicit layers.")
    SeuratObject::LayerData(assay, layer = "counts")
  })
  reductions <- SeuratObject::Reductions(view)
  spaces <- lapply(reductions, function(id) SeuratObject::Embeddings(view[[id]]))
  list(set_name = "core", cell_ids = cells,
       metadata = data.frame(cell_id = cells, md, check.names = FALSE),
       matrices = .named(matrices, assays), spaces = .named(spaces, reductions))
}

.import_report <- function(report) {
  base <- report$base
  report$counts <- c(matrices = base$n_matrices, spaces = base$n_spaces,
                     metadata_columns = nrow(base$metadata_fields), adopted = report$adopted)
  structure(report, class = c("scwb_import", class(report)))
}

print.scwb_import <- function(x, ...) {
  n <- x$counts
  quantity <- function(i, one, many = paste0(one, "s"))
    paste(n[[i]], if (n[[i]] == 1L) one else many)
  cat("Imported ", quantity("matrices", "matrix", "matrices"), ", ",
      quantity("spaces", "space"), ", ", quantity("metadata_columns", "metadata column"),
      " and ", quantity("adopted", "external fit"), ".\n", sep = "")
  for (candidate in x$candidates)
    cat(candidate$status, candidate$op, candidate$message, "\n")
  if (any(vapply(x$candidates, function(z) z$status %in% c("ambiguous", "compatible"), logical(1))))
    cat("Review $candidates and pass one complete selection to wb$adopt().\n")
  invisible(x)
}
