library(scwbClient)
path <- tempfile()
scworkbench::wb_close_bundle(scworkbench::wb_init_bundle(path))
wb <- scwb_open(path, read_only = TRUE)
stopifnot(identical(wb$summary()$activated, character()),
          inherits(try(wb$import_seurat(NULL), silent = TRUE), "try-error"),
          inherits(try(wb$adopt(NULL, NULL), silent = TRUE), "try-error"))
wb$close()

if (requireNamespace("SeuratObject", quietly = TRUE) && packageVersion("SeuratObject") >= "5") {
  counts <- matrix(1:24, 4L, dimnames = list(letters[1:4], LETTERS[1:6]))
  obj <- SeuratObject::CreateSeuratObject(counts)
  coords <- matrix(as.double(1:12), 6L, dimnames = list(colnames(obj), c("PC_1", "PC_2")))
  obj[["pca"]] <- SeuratObject::CreateDimReducObject(coords, key = "PC_", assay = "RNA")
  if ("wb_external_import" %in% getNamespaceExports("scworkbench")) {
    wb <- scwb_open(path)
    report <- wb$import_seurat(obj)
    stopifnot(report$adopted == 0L, !length(wb$adoption_receipts()),
              nrow(wb$summary()$spaces) == 1L, nrow(wb$summary()$matrices) == 1L)
    wb$close()
  } else {
    bundle <- scworkbench::wb_open_bundle(path)
    base <- do.call(scworkbench::wb_ingest_apply,
                    c(list(bundle = bundle, apply_mode = "atomic"), scwbClient:::.seurat_base(obj)))
    report <- scwbClient:::.import_report(list(base = base, candidates = list(), adopted = 0L))
    scworkbench::wb_close_bundle(bundle)
  }
  stopifnot(all(report$counts == c(1L, 1L, ncol(obj[[]]), 0L)),
            grepl("1 matrix, 1 space", capture.output(print(report))[1L], fixed = TRUE))
}

# Count committed closures only, even when several candidates were found.
for (status in c("failed", "skipped", "incompatible", "ambiguous", "existing", "adopted")) {
  result <- scwbClient:::.import_report(list(
    base = list(n_matrices = 2L, n_spaces = 3L, metadata_fields = data.frame(name = letters[1:12])),
    adopted = as.integer(status == "adopted"),
    candidates = list(list(status = status, op = "test::convert", message = "detail"))))
  lines <- capture.output(print(result))
  stopifnot(grepl("2 matrices, 3 spaces, 12 metadata columns", lines[1L], fixed = TRUE),
            grepl(if (status == "adopted") "1 external fit." else "0 external fits.", lines[1L], fixed = TRUE),
            any(grepl(status, lines, fixed = TRUE)),
            identical(any(grepl("wb$adopt", lines, fixed = TRUE)), status == "ambiguous"))
}
