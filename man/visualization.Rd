\name{visualization}
\alias{visualization}
\title{Visualize staged and retained single-cell results}
\description{
Use methods on a client returned by \code{\link{scwb_open}}.
Both return editable ggplot objects. Install ggplot2 to use these methods.
Plotting is observational. Plots are not automatically retained.
}
\section{Embedding plots}{
\code{wb$plot(space, color_by = NULL, matrix = NULL, features = NULL,
dims = c(1L, 2L), labels = FALSE, title = NULL, point_size = 0.65, alpha = 0.8)}

Use a space reference or a committed space ID. The two dimensions are
one-based and displayed in the specified order. Only cells with complete
coordinates for both appear. The cell count is shown in the caption.
Set color_by to a metadata column or a cell_vector reference. Numeric
values use a continuous scale. Set labels to TRUE to treat groups as
categories and place labels on cells near group medians.

Alternatively, supply a matrix reference or committed matrix ID and
one or more unique feature IDs. Each feature gets a panel with common
coordinates and color scale. No normalization is applied. Missing
observations are grey. Features without any measured values cause an error.
}
\section{Marker dot plots}{
\code{wb$dotplot(matrix, features, group_by, cells = NULL, title = NULL)}

Supply a matrix, unique feature IDs and a grouping metadata column or
cell_vector reference. By default all bundle cells are considered. Pass
unique cell IDs to restrict the population. Missing group assignments
are excluded. For each group and feature, dot area represents the
percentage of measured cells with value greater than zero. Color shows
the arithmetic mean on the stored scale, including measured zeros.
Unmeasured values do not enter either calculation. An NA label identifies
a group with no measurements. Use a count or nonnegative expression matrix
when interpreting positive values as detection.

Inspect the returned object's data field for the mean, percent,
measured cells and group total. Memory use grows with the number of
selected features and cells. Select a compact marker panel.
}
\examples{
\dontrun{
wb <- scwb_open("example.bundle", read_only = TRUE)
wb$plot("umap.rna.pca", color_by = "sample")
wb$plot("rna.pca", matrix = "logrna", features = c("Cd19", "Pax5"))
wb$dotplot("logrna", c("Cd19", "Pax5"), "sample")
wb$close()
}
}
