\name{scwb_methods}
\alias{scwb_methods}
\title{List the reference methods for each primitive kind}
\usage{
scwb_methods(kind = NULL)
}
\arguments{
\item{kind}{An exact core primitive kind, or NULL for all kinds.}
}
\description{
Read the installed primitive vocabulary and its client methods without a bundle.
An open client offers the same catalogue through \code{wb$methods(kind)}.
Use \code{ref$methods()} to list method names for one reference in its current state.
}
\value{
A data frame with one row per kind and method. The availability column describes
the lifecycle requirement. The description includes additional payload requirements.
Listing a method does not validate or load any particular result.
}
\details{
For example, \code{graph$nodes()} gives node IDs including isolates.
Use \code{graph$bindings()} to inspect explicit mappings to scientific axes.
A feature table requires an unambiguous text feature_id column for \code{$features()}.
Use \code{ref$next_ops()} for candidate consumers. See \link{discovery}.
For a model, \code{$parameters()} describes the producing operation.
Some getters read the complete result, including table dimensions.
}
\examples{
scwb_methods("space")
subset(scwb_methods(), method == "cells")
}
\seealso{\code{\link{scwb_ref}}}
