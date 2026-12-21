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
Use \code{ref$certificate()} on a retained result for its core provenance certificate.
This can require integrity checks. For a matrix or space use \code{ref$cells()}
and \code{ref$dimensions()}. Matrices also support \code{ref$features()}.
Cell vectors provide \code{ref$cells()}. On a table, use \code{ref$columns()}.
For a feature table with a canonical text feature ID column,
\code{ref$features()} gives the unique IDs in order of first appearance.
The corresponding workbench methods remain available.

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
