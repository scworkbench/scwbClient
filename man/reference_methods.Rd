\name{scwb_ref}
\alias{scwb_ref}
\alias{$.scwb_ref}
\alias{$.scwb_outputs}
\title{Inspect a result or retain staged outputs}
\description{
Each output is a lightweight reference to a result in one open client.
Keep that client open while using the reference. For example, after a fit
use \code{latent <- fit$space} and \code{latent$methods()}.
}
\details{
Use \code{\link{scwb_methods}()} for the full list by primitive kind.
\code{ref$methods()} returns available method names. Use \code{ref$describe()}
for the result type, key and current state, \code{ref$history()} for its run
and \code{ref$preview(n = 6L)} for a preview. Where available,
\code{ref$data()} retrieves the scientific value and
\code{ref$edges(max_edges = 1000000L)} exports a retained graph's edges.
Use \code{path <- ref$ancestry()} for a retained output. The dependency-ordered
\code{path$steps} has one row per contributing run with list columns for input
and output keys, recorded parameters, declared defaults and symbolic inputs.
A recorded value equal to a default does not establish who selected it.
\code{path$details[[i]]} gives the full run at step i. The chronology orders
steps by recorded time. Nodes, edges and source inputs are available through
\code{path$nodes}, \code{path$edges} and \code{path$sources}. Ambiguous producers
or cycles raise an error.
\par
Use \code{impact <- ref$descendants()} on a retained result for the downstream
runs in dependency order, excluding the producing run. The report includes
\code{steps}, \code{details}, \code{chronology}, \code{nodes} and \code{edges}.
Nodes include the starting result. Steps list the other inputs to a join
without expanding their histories. A leaf has zero steps.
\code{impact$capsules} records each evidence link from the starting result
or a downstream result. Use \code{unique(impact$capsules$capsule_id)} for
the distinct IDs. This records potential dependencies, without rerunning
operations or changing decisions. For decisions use \code{wb$decisions()} separately.
This read-only inspection establishes neither replayability nor exact external
input identity.
Use \code{ref$certificate()} on a retained result for its core provenance certificate.
This can require integrity checks. For a matrix or space use \code{ref$cells()}
and \code{ref$dimensions()}. Matrices also support \code{ref$features()}.
Cell vectors provide \code{ref$cells()}. On a table, use \code{ref$columns()}.
For a feature table with a canonical text feature ID column,
\code{ref$features()} gives the unique IDs in order of first appearance.
The corresponding workbench methods remain available.

On staged and reopened models, \code{model$metadata()} returns a named
list of pack descriptors. Each value is a plain, nonmissing character,
logical, integer or finite double scalar. The result is an empty list
when no descriptors were recorded. Use \code{model$cells()} for the
ordered fitted cell IDs and \code{model$source_ref()} for the registered
capture's \code{source_id} and \code{sha256}. These two methods return
\code{NULL} when core has no corresponding record. Use
\code{model$certificate()} for the retained artifact's provenance.

\code{saved <- ref$keep()} publishes one selected output with its required
companions and returns its retained reference. To select all outputs of a
run together, use \code{saved <- fit$keep()}. This returns a named output
collection. An output literally named \code{keep} has priority over the
collection method. Use \code{wb$keep(...)} for custom selections and
\code{wb$plan_keep(...)} to inspect omitted outputs. Publication finishes
the staged session. Save the returned references' keys with
\code{saveRDS(wb$keys(saved), "keys.rds")}. In a fresh client use
\code{wb$reopen(readRDS("keys.rds"))}.

The reference has a weak link to the client. A serialized reference cannot
access the original connection, and closing or collecting the client ends
method access. The original metadata fields including \code{ref$key}
remain available. A staged key is not a retained key.
}
\seealso{\code{\link{scwb_open}}}
