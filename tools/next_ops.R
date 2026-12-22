library(scwbClient)
library(scworkbench)
path <- tempfile()
b <- wb_init_bundle(path)
set.seed(42)
ids <- paste0("cell", 1:60)
labels <- rep(c("A","B","C"), each = 20)
invisible(wb_define_cells(b, ids, metadata = data.frame(cell_id = ids, group = labels)))
t <- seq(0, 1, length.out = length(ids))
coords <- cbind(one = t, two = sin(4*t), three = cos(4*t)) + matrix(rnorm(180, sd = .012), 60)
rownames(coords) <- ids
invisible(wb_add_space(b, "latent", coords))
invisible(wb_add_space(b, "plot", coords[,1:2]))
wb_close_bundle(b)
wb <- scwb_open(path, packs = "scwbTrajectory")
group <- wb$ops$core$metadata_cell_vector(source_column = "group", vector_name = "condition")$vector
fit <- wb$ops$scwbtrajectory$slingshot_fit(fit_space = "latent", clusters = group,
  start.clus = "A", model_id_out = "lineage")
project <- "scwbtrajectory::slingshot_project"
wrong <- "scwbtrajectory::monocle3_project"
check <- function(model) {
  stopifnot("next_ops" %in% model$methods())
  hits <- model$next_ops()
  print(hits)
  stopifnot(identical(capture.output(print(hits, full = TRUE)), capture.output(print(as.data.frame(hits)))))
  i <- match(project, hits$operation)
  stopifnot(!is.na(i), hits$compatibility[i] == "compatible",
    hits$accepts[i] == "model", hits$outputs[i] == "curves",
    !wrong %in% hits$operation,
    project %in% model$next_ops("curves", limit = 2L)$operation,
    !"scwblatent::peakvi_project" %in% hits$operation,
    !"scwbrepresentation::umap_transform" %in% hits$operation,
    !is.unsorted(hits$compatibility), nrow(model$next_ops("xyzzy")) == 0L)
  selected <- wb$search(from = model)
  stopifnot(setequal(hits$operation, selected$operation),
    wrong %in% wb$search(scope = "active")$operation,
    inherits(try(wb$guide(wrong, from = model), silent = TRUE), "try-error"))
  g <- wb$guide(project, from = model, format = "list")
  stopifnot(grepl(model$key, g$call_text, fixed = TRUE))
}
stopifnot(grepl("next_ops", tryCatch(fit$curves, error = conditionMessage)),
          grepl("next_ops", tryCatch(fit$model$data(), error = conditionMessage)))
check(fit$model)
saved <- wb$keep(fit, group = group)
key <- saved$model$key
wb$close()
wb <- scwb_open(path, packs = "scwbTrajectory")
model <- wb$get(key)
check(model)
display <- wb$ops$scwbtrajectory$slingshot_project(model = model, plot_space = "plot")
stopifnot(nrow(display$curves$data()) > 0)
wb$close()
stopifnot(inherits(try(model$next_ops(), silent = TRUE), "try-error"))
cat("PASS Slingshot staged and retained discovery and projection\n")
