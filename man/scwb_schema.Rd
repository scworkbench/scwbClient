\name{scwb_schema}
\alias{scwb_schema}
\title{Inspect client return shapes without opening a bundle}
\description{Read selected fields and table column types for common client methods.
An open client exposes the same function as \code{wb$schema(method = NULL)}.}
\usage{scwb_schema(method = NULL)}
\arguments{\item{method}{One of \code{"decision"}, \code{"history"}, \code{"ancestry"},
\code{"descendants"}, \code{"keep"}, \code{"edges"} or \code{"data"}. Omit for all.}}
\value{A named list of descriptions, or the selected entry. The data entry
is a character vector indexed by result kind. Table columns are named vectors
of R types in return order. Edge attributes follow the fixed columns.}
\details{
For a reference, \code{wb$history(ref)$run$params} contains the recorded
operation parameters. For example, after building a graph with \code{k = 5L},
\code{wb$history(ref)$run$params$k} gives \code{5L}. Without a reference,
\code{wb$history()} returns the run history data frame.

For one reference without a label or explicit \code{.include},
\code{saved <- wb$keep(ref)} returns a retained reference with \code{saved$key}.
Passing a whole operation result preserves its named collection.
\code{saved <- wb$keep(network = result)} returns a named collection of retained
references. Save \code{saved$network$key} for reuse with \code{wb$get()}.
Use \code{nrow(wb$edges(saved$network))} to count edges of a retained graph.
Use \code{wb$decision(id)$evidence[[label]]} for the bound result reference.
The reference exposes \code{$kind} and \code{$id}. A missing reference is
\code{NULL}. The raw input table describes storage entities.
See \link{decisions} for ordered evidence and \link{result_data} for result formats.
}
\examples{
names(scwb_schema())
scwb_schema("decision")$inputs$columns
scwb_schema("edges")$columns
scwb_schema("data")[["cell_vector"]]
}
