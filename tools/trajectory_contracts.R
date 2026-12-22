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
# The review excludes cells throughout the axis. A mistaken selector must not
# pause the writer, alter this choice or invalidate the preceding output.
reviewed_ids <- ids[-seq(3,60,10)]
op <- wb$ops$scwbtrajectory
before <- wb$staged()
err <- tryCatch(op$slingshot_fit(fit_space = "latent", clusters = group,
  cell_set = reviewed_ids, model_id_out = "bad"), error = identity)
stopifnot(inherits(err, "error"), grepl("cell_ids = reviewed_ids", conditionMessage(err), fixed = TRUE),
          identical(wb$staged(), before), !wb$summary()$paused)
fit <- op$slingshot_fit(fit_space = "latent", clusters = group,
  start.clus = "A", model_id_out = "lineage", cell_ids = reviewed_ids)
check <- function(fit) {
  stopifnot(setequal(fit$lineage_weights$cells(), reviewed_ids),
            all(fit$pseudotime$cells() %in% reviewed_ids))
  for (slot in c("pseudotime", "lineage_weights")) {
    hit <- fit[[slot]]$next_ops("trajectory_order", scope = "active")
    i <- match("scwbtrajectory::trajectory_order", hit$operation)
    expected <- if (slot == "pseudotime") slot else "weights"
    stopifnot(!is.na(i), hit$compatibility[i] == "compatible", hit$accepts[i] == expected)
  }
  key <- fit$pseudotime$keys()[1]
  auto <- op$trajectory_order(pseudotime = fit, weights = fit, key = key, cell_ids = reviewed_ids)
  direct <- op$trajectory_order(pseudotime = fit$pseudotime, weights = fit$lineage_weights,
                                key = key, cell_ids = reviewed_ids)
  stopifnot(identical(auto$order$data(), direct$order$data()),
            setequal(auto$order$data()$cell_id, reviewed_ids))
  cat("PASS trajectory selection and order with",length(reviewed_ids),"of",length(ids),"cells\n")
}
check(fit)
saved <- wb$keep(fit, .warn = FALSE)
keys <- wb$keys(saved)
wb$close()
wb <- scwb_open(path, packs = "scwbTrajectory")
op <- wb$ops$scwbtrajectory
fit <- wb$reopen(keys)
check(fit)
projection <- op$slingshot_project(model = fit$model, plot_space = "plot")
stopifnot(nrow(projection$curves$data()) > 0L)
wb$close()
cat("PASS projection of selected model onto full UMAP-like display\n")
