\name{capsule}
\alias{capsule}
\alias{capsules}
\title{Register custom figures, tables and reports}
\description{
Use a writable client with no active session. Pass already retained inputs
directly. Publish staged inputs with \code{wb$keep()} before registration.
Registration copies existing external
files into the bundle without running the script or closing the client.
}
\details{
\code{wb$capsule(name, inputs, script, outputs, purpose, rationale,
catalog_review, description = NULL, parameters = list(), command = NULL,
runtime = list(), executed_at = NULL, created_by = NULL, language = NULL,
family_hint = NULL, relationships = list(), limitations = list())}
returns the core capsule record including \code{capsule_id}, ordered
\code{inputs} and \code{outputs}.

Supply a unique name and a uniquely named list of current retained results
from this client or their full keys. A named character vector from
\code{wb$keys(saved)} also works after reopening the same bundle.
Use \code{script} for the source path and \code{outputs} for a named list
of files, each with \code{path}, \code{role} and \code{media_type}.
Use \code{custom_visualization} for custom plots and
\code{dataset_specific_reporting} for a handover report. Explain the
custom work in \code{rationale}.

Supply your own \code{catalog_review} list with \code{catalog_identity},
\code{catalog_version}, \code{reviewed_at}, \code{candidate_op_names}
and \code{decision}. Use \code{retain_as_capsule} only when justified
by your review. Run standard transformations as registered operations.
Provide execution details only if known. Core validates the files and
declarations as described in \link[scworkbench]{wb_capsule_register}.
The families \code{decision_note} and \code{decision_review} are reserved
for \link{decisions}.
}
\examples{
\dontrun{
# review records your catalog review for this handover.
cap <- wb$capsule("Map handover", inputs = list(map = saved$map),
  script = "handover.R",
  outputs = list(report = list(path = "handover.md", role = "report",
                              media_type = "text/markdown")),
  purpose = "dataset_specific_reporting",
  rationale = "Document the map for this study.", catalog_review = review)
cap$inputs
}
}
