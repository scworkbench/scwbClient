\name{decisions}
\alias{decisions}
\alias{decide}
\alias{decision}
\title{Record and inspect scientific decisions in a bundle}
\description{
Use these methods on a client returned by \code{scwb_open()}.
A decision capsule binds a documentary report to the accepted entities
behind retained results. It records a judgment and leaves the analysis unchanged.
}
\details{
\code{wb$decide(title, rationale, evidence, decided_by, alternatives = NULL,
uncertainty = NULL, recorded_by = decided_by, decided_at = NULL,
correction_of = NULL)} returns the registered capsule, including
\code{capsule_id}. Use a unique title, a reason and the name of the person
or agent responsible. Supply one retained reference, its full key, or a
list of those values. Optional list names label evidence. Finish the active
session with \code{wb$keep()} first. Only the bundle writer may register a decision.

Each optional text field takes a single string. Give the original decision
date when recording retrospectively. Registration time is recorded separately.
Use \code{recorded_by} when recording another person's decision.
Only use \code{correction_of} with the capsule ID of an earlier decision
that needs correction. Both remain discoverable.

\code{wb$decisions(for_result = NULL)} returns a data frame of capsule IDs,
titles and registration times for the \code{decision_note} family. A retained
reference or key filters by bound entity kind and ID. This is a direct lookup
and does not include downstream or upstream results.

\code{wb$decision(capsule_id)} returns the public capsule record with
\code{inputs}, \code{relationships} and verified plain-text and Markdown
\code{reports}. Read a client-created report with \code{$reports$decision}.
Reading never runs the saved script. Both lookup methods support read-only clients.
}
\seealso{\code{\link{scwb_open}}, \code{\link[scworkbench]{wb_capsule_register}}}
