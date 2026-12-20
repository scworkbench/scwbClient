\name{verification}
\alias{verification}
\alias{scwb_verification}
\title{Verify the saved investigation before handoff}
\description{
Use \code{wb$verify(required = character(), progress = FALSE)} on a quiet
bundle. Supply character keys from \code{wb$keys()} for results the recipient
must be able to reopen. Set \code{progress = TRUE} for progress messages.
}
\details{
This calls \code{\link[scworkbench]{wb_bundle_validation_report}} once at
the content level. Core checks SQLite integrity, registered payloads, recorded
provenance dependencies, capsule files and evidence bindings, including
decision history. Reading and hashing large payloads can take time.
The client then inventories recorded outputs and resolves the required keys.
An unresolved output is a warning unless requested. Review the coverage and
warnings for unverifiable identities and external sources.

Use \code{wb$handoff()} for staged work and \code{wb$review_decisions()} for
possible changes to evidence. Verification does not replay computations,
check scientific conclusions, inspect unregistered reports or certify finalized
recipient transfer. Use core recipient validation separately on a closed copy.

A nonempty SQLite write-ahead log blocks path validation. Close all writers
normally, reopen read-only and retry. Never delete journal files. Verification
does not checkpoint, modify or repair a bundle. If opening the client fails,
call core validation directly on the bundle path.
}
\value{
A list with logical \code{ok} and \code{status} equal to \code{ok},
\code{ok_with_warnings}, \code{error} or \code{blocked}. Warnings permit
\code{ok = TRUE}. Inspect \code{required}, \code{retained}, \code{unresolved},
\code{index_error} and \code{diagnostics}. When core validation fails or
the index cannot be read, required keys are unchecked and both inventories
are NULL. The complete \code{core} report includes \code{content_coverage}
and \code{skipped_checks}.
}
\examples{
\dontrun{
reader <- scwb_open("analysis.bundle", read_only = TRUE)
report <- reader$verify(required = saved_keys)
print(report)
reader$close()
stopifnot(report$ok)
}
}
