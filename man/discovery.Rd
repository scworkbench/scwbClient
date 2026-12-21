\name{discovery}
\alias{discovery}
\title{Discover operations and inspect candidate inputs}
\description{
Use methods on a client returned by \code{\link{scwb_open}}. Suggestions are
deterministic and local. They use the registered catalog, current bundle and
staged results. They never run an operation.
}
\section{Methods}{
\code{wb$search(query = "", ..., produces = NULL, from = NULL,
include_deprecated = FALSE, explain = FALSE)} restricts candidates by exact
output primitive kind and by input kind matching a reference. Supply
capabilities as named string arguments. With \code{explain = TRUE}, the
table includes rows with conflicting or missing declarations, showing
\code{exact}, \code{undeclared} and \code{conflicts}. The query and kind
constraints still apply. Exact refers to declared capabilities, without
certifying methodological agreement. Deprecated operations are excluded
from search and suggestions by default. Include them in search explicitly
or select one directly by name. Use \code{wb$help()} for its replacement.


\code{wb$suggest(from = NULL, query = "", limit = 10L)} returns a ranked
data frame. Supply one output reference as \code{from} to require a matching
input kind. An optional text query matches terms in names, titles, intents,
descriptions and signatures. Use \code{limit = Inf} to show all hits.
Operation names outrank incidental mentions, then candidates with fewer
missing required inputs are preferred. The accepts column identifies
matching slots. A blank missing_inputs field means a candidate of each
required kind exists. Required parameters still need values.
Model families, axis coverage, table schemas, scientific assumptions and
cross-input constraints require separate validation. A candidate may be
unsuitable even when no required kind is missing.

\code{wb$inputs(operation)} lists candidate references or imported IDs by
input. Use a staged or retained key with \code{wb$get(key)} in this client.
When there is no key, use the bundle identifier shown.

\code{wb$guide(operation, from = NULL, format = c("text", "list", "compact"))} prints a call template, counts and
parameter help by default. Use \code{format = "compact"} for required
arguments, defaults, the call template, named outputs and the declared algorithm
and definition when available. Use \code{format = "list"} to retrieve the
guide silently. The call_text field includes named output selectors, call is an R expression,
and parameters and outputs are named lists.
When core declares scientific arguments, inspect
\code{guide$interface$scientific_arguments} for their role, scope, origin
and accepted forms. The printed guide summarizes these fields. Ambiguous names raise
scwb_ambiguous_operation with qualified candidates. The reference is placed in the matching slot when unique.
Replace symbols beginning with choose_ with explicit values. Review defaults
before running any call. The invisible result contains the call object,
input tables, interface and optional example metadata. An installed pack
can suggest additional choices for a common use case. These appear in
the template and do not change the required arguments of the operation.
The returned \code{example$path} points to a complete script for inspection.
The client never sources it. The template assumes the client is named wb.
}
\examples{
\dontrun{
wb <- scwb_open("example.bundle", packs = "scwbRepresentation")
wb$suggest(query = "cluster")
wb$inputs("pca_fit")
wb$guide("pca_fit")
wb$close()
}
}
