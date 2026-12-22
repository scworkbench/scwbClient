\name{result_data}
\alias{result_data}
\title{Inspect, retrieve and export one result}
\description{
Use methods on a client returned by \code{\link{scwb_open}}. Supply a single
output reference, such as \code{fit$space}. A reopened client needs its own
reference from \code{wb$get(saved_key)}. Use the key returned by \code{wb$keep()}
for durable access.
}
\section{Methods}{
\code{wb$describe(ref)} returns the resolved key, operation, output, kind, state and
expected format without reading the data payload. The \code{example} field
shows how to inspect a value of this kind. Run \code{ref$dimensions()} for
matrices and spaces or \code{ref$columns()} for tables. Use
\code{ref$coordinates()} for a matrix of coordinates in any dimension.

\code{wb$data(ref)} retrieves the value for analysis. Pass the original
reference directly as an input to other operations. The returned data
are for use in R. This method never substitutes a reference for data.
Use \code{wb$get(key)} or \code{wb$reopen(keys)} to retrieve references.
\itemize{
  \item Observation and feature tables give a data frame.
  \item Cell vectors keep the stored values and use cell IDs as names.
  \item Cell vector families such as neighbour distances give a table of
  keys, cell IDs and values. Rectangular families keep their key-by-cell
  matrix layout and have the same preview and export limits as count matrices.
  \item Spaces have cells in rows. Two dimensions give a data frame with
  \code{cell_id}, \code{x} and \code{y}. Other dimensions give a matrix
  with cell IDs as row names.
  \item A registered single-fragment expression or accessibility matrix
  gives a BPCells handle, features by cells. Use it while the client and
  its current workspace are open. Use core fragment-aware getters for a
  multi-fragment matrix.
  \item Projected paths give a data frame with key, point, x and y.
  Group by key and order by point when drawing curves.
  Space paths give space_id, path_id, point, dim and value.
  Relations give key, cell_id and any recorded weight, value and distance.
  \item Retained ordinary graphs give the same edge table as \code{wb$edges(ref)}
  with its default edge limit. Keep a staged graph first.
  \item Models and unsupported kinds raise an error with guidance.
  Pass the model reference directly to operations. No model is executed
  or deserialized. Inspect \code{wb$history(ref)} for provenance.
}
\code{wb$load(ref)} keeps its lower-level contract, including core primitives
for staged results and retained artifacts.

\code{wb$preview(ref, n = 6L)} accepts a whole number from 1 to 100. For
expression or accessibility matrices it reads at most \code{n} features
by \code{n} cells into a dense matrix. For tables, vectors and spaces it
loads the value and displays the first \code{n} rows or elements. For
graphs, models and unsupported results it returns the description.

\code{wb$edges(ref, max_edges = 1000000L)} reads retained ordinary graphs
as edge_id, source, target, direction and recorded double precision weight
and distance columns. Isolated nodes and other attributes stay in the graph.
Use core's wb_art_graph_slice for larger or non-pairwise graphs.

\code{wb$export(ref, path)} writes a flat table, space, retained edge list or cell vector to a
new file in an existing directory outside the bundle and session root.
Use \code{.tsv}, \code{.csv}, \code{.tsv.gz} or \code{.csv.gz}. Space and
vector exports include an explicit \code{cell_id} column. Table exports
preserve columns and omit R row names. A successful export invisibly
returns the absolute destination path. Publication uses a hard link in
the destination directory, so the filesystem must support hard links.
Exports are separate files. Use \code{wb$keep()} to retain a result.
}
\examples{
\dontrun{
wb <- scwb_open("analysis.bundle", read_only = TRUE)
maps <- subset(wb$results(), kind == "space_2d" & state == "retained")
stopifnot(nrow(maps) == 1L)
map <- wb$get(maps$key)
wb$describe(map)
wb$preview(map)
xy <- wb$data(map)
wb$export(map, "coordinates.tsv.gz")
wb$close()
}
}
