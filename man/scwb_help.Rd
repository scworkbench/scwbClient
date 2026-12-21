\name{scwb_help}
\alias{scwb_help}
\title{Read a task guide before opening a bundle}
\usage{
scwb_help(topic = "start")
}
\arguments{
\item{topic}{One of \code{start}, \code{import}, \code{metadata}, \code{continue}, \code{sessions},
\code{primitives}, \code{workflow}, \code{discovery}, \code{results}, \code{external_analysis},
\code{record}, \code{decisions}, \code{decision_examples}, \code{packs}, \code{tutorial} or \code{reference}.}
}
\description{
Print one Markdown guide from the installed scworkbench package.
Requires a core installation containing the selected guide. No open bundle
or activated operation pack is required. For operation-specific parameters
use the open client's \code{wb$guide()} method.
}
\value{The path to the guide, invisibly. Relative links start in its directory.}
\examples{
if (nzchar(system.file("onboarding", "START_HERE.md", package = "scworkbench"))) {
  scwb_help()
}
}
