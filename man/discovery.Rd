\name{discovery}
\alias{discovery}
\title{Discover operations and inspect candidate inputs}
\description{
Use methods on a client returned by \code{\link{scwb_open}}. Suggestions are
deterministic and local. They use operation declarations, the current bundle and
staged results. They never run an operation.
}
\section{Methods}{
Search and guides include installed packs by default. Suggestions default to
activated packs. Select \code{scope = "active"} or \code{scope = "all"}
when searching or suggesting. Results include \code{package}, \code{namespace}, \code{active}
and \code{activate}. For example, try \code{wb$search("Leiden")}, then
\code{wb$guide("scwbnetworks::graph_communities", format = "compact")}.
Search returns all matches in a data frame. Printing previews up to eight
rows in search order and reports the total. For example, use
\code{hits <- wb$search("de")} and \code{print(hits, full = TRUE)} to
inspect every match and activation command. Use \code{as.data.frame(hits)}
for ordinary data frame printing. Filtering and indexing use the full table.
The first all-pack lookup reads visible R library declarations and caches
them until \code{wb$refresh()}. A preview does not load an inactive pack,
verify its runner or guarantee the package will activate.

\code{wb$activate("scwbNetworks")} loads trusted package code and refreshes
\code{wb$ops}. Supply several names as separate arguments or a character
vector. For \code{scwb_open}, \code{wb$activate} and \code{wb$refresh},
use a package name such as \code{scwbNetworks} or its exact operation
namespace \code{scwbnetworks}. An exact package name takes precedence over
other package spellings. Otherwise package matching ignores case. If the
result matches multiple packages, including via an exact namespace, the
client raises \code{scwb_ambiguous_pack} with candidate package names.
Check the package before activating it. Activation applies to this R process. Refresh other open clients before
using them. Reacquire operation handles after activation.

\code{wb$search(query = "", ..., produces = NULL, from = NULL,
include_deprecated = FALSE, explain = FALSE, scope = c("all", "active"))} restricts candidates by exact
output primitive kind and by input kind matching a reference. Search also
matches words in the declared algorithm, references and capabilities before
activation. Inspect the method to confirm its settings and assay. Supply
capabilities as named string arguments. With \code{explain = TRUE}, the
table includes rows with conflicting or missing declarations, showing
\code{exact}, \code{undeclared} and \code{conflicts}. The query and kind
constraints still apply. Exact refers to declared capabilities, without
certifying methodological agreement. Deprecated operations are excluded
from search and suggestions by default. Include them in search explicitly
or select one directly by name. Use \code{wb$help()} for its replacement.


\code{ref$next_ops(query = "", limit = Inf, scope = c("all", "active"))}
lists candidate operations for one staged or retained result. The default
printout is compact. Use \code{print(hits, full = TRUE)} for the underlying
table, including per-slot reasons and activation commands. For instance,
\code{fit$model$next_ops("curves")} looks for curve operations.
Search, suggestions and guides with \code{from} check matching direct slots
using core's compatibility resolver. A proven mismatch removes that slot.
At least one confirmed slot gives an operation status of \code{compatible}.
Otherwise a remaining candidate is \code{unknown}. This includes
core operations without a pack contract and cases with insufficient evidence.
Inactive pack checks use installed declarations without activating the pack.
Check the reason for each slot and rerun after activating a trusted pack.
Confirmed operations rank ahead of unknowns within ordinary search and suggestions.

\code{wb$suggest(from = NULL, query = "", limit = 10L, scope = c("active", "all"))} returns a ranked
data frame. Supply one output reference as \code{from} to require a matching
input kind. An optional text query matches terms in names, titles, intents,
descriptions and signatures. Use \code{limit = Inf} to show all hits.
Operation names outrank incidental mentions, then candidates with fewer
missing required inputs are preferred. The accepts column identifies
matching slots. A blank missing_inputs field means a candidate of each
required kind exists. Required parameters still need values.
Only the supplied reference receives contract checks. Axis coverage, scientific assumptions and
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
Check \code{guide$input_notes} for help on optional primitive inputs and
parameters mentioned by name in that help. These notes also appear as
comments in \code{guide$call_text}. They never set argument values.
A pack can include example arguments in its template to demonstrate one
valid choice among alternatives.

Use \code{ls(wb)} for client bindings and \code{ref$methods()} for reference
methods. Missing client bindings accessed with \code{$} emit a hint and
return \code{NULL}. Use \code{wb[["name"]]} for silent optional probes.
To filter retained results use \code{subset(wb$results(), kind == "matrix")}.

Inspect \code{guide$outputs[[output_name]]$columns} for the ordered fields
of a table or tabular primitive view. Each entry records its name, type,
description and optional condition \code{when}. Names in braces expand from
inputs or settings. The type \code{source} inherits the input type and
\code{numeric} allows integer or double storage. For conditional fields,
inspect the actual result with \code{names(wb$data(ref))}. Dense families
return a matrix instead of the long view. The compact guide lists field names
and the full guide gives their definitions. Missing column documentation
does not imply an empty table.
The \code{walkthrough} field is the installed path of the owning pack's
optional Markdown guide, or \code{NULL}. Inspect the guide with
\code{readLines(guide$walkthrough)} when present. Discovery does not execute it.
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
