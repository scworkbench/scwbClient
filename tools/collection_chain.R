# A single synthetic run across RNA, Representation, Networks and Statistics.
library(scwbClient)
set.seed(37)
ids <- paste0("cell", seq_len(48L), "-", rep(c("A", "B"), 24L))
counts <- matrix(rpois(40*48, 4), 40, dimnames = list(paste0("G",1:40), ids))
counts[1:12, 1:24] <- counts[1:12, 1:24] + 8
path <- tempfile()
b <- scworkbench::wb_init_bundle(path)
invisible(scworkbench::wb_define_cells(b, ids))
invisible(scworkbench::wb_attach_matrix(b, "rna", counts, feature_type = "gene"))
scworkbench::wb_close_bundle(b)
wb <- scwb_open(path, packs = c("scwbRNA", "scwbRepresentation",
  "scwbNetworks", "scwbStatistics"), progress = FALSE)
rna <- wb$ops$scwbrna
rep_ops <- wb$ops$scwbrepresentation
nets <- wb$ops$scwbnetworks
norm <- rna$matrix_log_normalize(matrix = "rna", output_matrix_id = "logrna")
fit <- rep_ops$pca_fit(matrix = norm, n_components = 5L, seed = 1L)
nn <- rep_ops$knn_neighbors(space = fit, query_cells = ids,
  candidate_cells = ids, k = 6L, include_query = TRUE, backend = "rann_exact")
graph <- nets$graph_from_neighbors(neighbors = nn, k = 5L,
  symmetrize = "union", weighting = "inverse_distance")
groups <- nets$graph_communities(source = graph, weight_attribute = "weight",
  resolution = 1.2, iterations = 2L, seed = 4L)
labels <- nets$communities_to_cells(memberships = groups, space = fit)
sample <- rna$cell_suffix_label()
result <- wb$ops$scwbstatistics$cell_vector_association(a = labels, b = sample,
  method = "chisq")
inputs <- function(ref) wb$history(ref)$run$inputs$user_inputs
stopifnot(identical(inputs(fit$space)$matrix$output, "matrix"),
  identical(inputs(nn$neighbors)$space$output, "space"),
  identical(inputs(graph$result)$neighbors$output, "neighbors"),
  identical(inputs(groups$memberships)$source$output, "result"),
  identical(inputs(labels$clusters)$memberships$output, "memberships"),
  identical(inputs(result$summary)$a$output, "clusters"),
  identical(inputs(result$summary)$b$output, "labels"))
wb$close()
cat("PASS cross-pack matrix, space, neighbors, memberships and cell labels\n")
