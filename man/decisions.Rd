\name{decisions}
\alias{decisions}
\alias{review_decisions}
\alias{resolve_decision}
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
correction_of = NULL, supersedes = NULL)} returns the registered capsule, including
\code{capsule_id}, \code{rationale} and \code{fields} as in \code{wb$decision()}.
For a new decision use a unique title, a reason and the name of the person
or agent responsible. Supply one retained reference, its full key, or a
list of those values. Optional list names label evidence. Finish the active
session with \code{wb$keep()} first. Only the bundle writer may register a decision.

Repeating an identical submission returns the current capsule without writing
another version. This checks the title, all supplied metadata, relationship,
and ordered evidence labels, keys and bound entities. A changed submission
with the same title needs explicit supersession. An unchanged replacement
targeting the current ID is a no-op. A retry using a stale predecessor succeeds
only when the exact direct replacement is still current. Give a distinct title
for a separate judgment.

Each optional text field takes a single string. Give the original decision
date when recording retrospectively. Registration time is recorded separately.
Use \code{recorded_by} when recording another person's decision.
Supply \code{supersedes} with the current decision ID to replace a judgment.
The title can be reused. Provide the full replacement evidence and rationale.
Recomputing results never revises a decision.
Use \code{correction_of} alone for a separate, uniquely titled annotation
that leaves the previous decision current.

\code{wb$decisions(for_result = NULL, include_history = FALSE)} lists
current decisions with title, rationale, registration time, status and direct
\code{supersedes} and \code{superseded_by} IDs. Set \code{include_history = TRUE}
to include earlier versions. A retained
reference or key filters by bound entity kind and ID. This is a direct lookup
and does not include downstream or upstream results.

\code{wb$decision(capsule_id)} returns the public capsule record with
the scientific \code{rationale}, the underlying registry rationale in
\code{capsule_rationale}, and the named list \code{fields} of recorded
parameters including \code{evidence_keys}. It also includes
\code{inputs}, \code{relationships} and verified plain-text and Markdown
\code{reports}. Read a client-created report with \code{$reports$decision}.

\code{wb$decision(id)$evidence} is a named list in input order. Each
available result is a retained \code{scwb_ref} from this client. For evidence
labelled \code{graph}, use \code{entry <- wb$decision(id)} and
\code{g <- entry$evidence$graph}. Inspect the primitive with \code{g$kind},
the result key with \code{g$key}, the bound entity with \code{g$storage}
and \code{g$id}, and the graph edges with \code{g$edges()}.
An entry is \code{NULL} if its key is missing, unavailable or inconsistent
with its binding. Inspect \code{entry$inputs} for the original record.

\code{wb$decision(id)$inputs} is a data frame with one row per binding.
Columns in order are \code{input_order} (integer starting at one), then
\code{input_name}, \code{entity_kind}, \code{entity_id}, \code{content_sha256},
\code{content_identity_scheme} and \code{observed_identity_json} (character).
Use the labels in row order to index the named list of retained keys.
\preformatted{
entry <- wb$decision(id)
bindings <- entry$inputs
nrow(bindings)
hashes <- setNames(bindings$content_sha256, bindings$input_name)
evidence <- unlist(entry$fields$evidence_keys[bindings$input_name], use.names = TRUE)
}
Inspect types with \code{scwb_schema("decision")$inputs$columns}.
The record's \code{capsule_id}, \code{supersedes} and \code{superseded_by}
identify the decision, predecessor and successor. Absent links are \code{NA}.

\code{wb$review_decisions()} returns pending rows for later retained outputs
with the same operation, output, primitive and nonempty set of named input
entities. Parameters may differ. Times are compared to second precision.
Inspect indirect evidence and changes in upstream inputs separately.
\code{wb$handoff()$decision_reviews} reports pending rows, or NULL if the
check is unavailable. The advisory after retention respects \code{.warn}.

\code{wb$resolve_decision(review, action, reason, decided_by, rationale = NULL)}
takes one pending row and returns a registered capsule. Use \code{"preserve"}
to document a separate branch with both bindings and leave the decision current.
Read these records via \code{wb$decision(id)$preserved_branches}.
Use \code{"reaffirm"} to retain the rationale or \code{"revise"} with a new
rationale. Both replace the selected binding in a superseding decision and
carry over all other evidence, alternatives and uncertainty. Refresh pending
rows after each action. Use \code{wb$decide()} for a full rewrite.

Reading never runs the saved script. Both lookup methods support read-only clients.
}
\seealso{\code{\link{scwb_open}}, \code{\link[scworkbench]{wb_capsule_register}}}
