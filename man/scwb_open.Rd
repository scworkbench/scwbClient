\name{scwb_open}
\alias{scwb_open}
\alias{scwbClient}
\alias{scwbClient-package}
\title{Open an existing scworkbench analysis}
\usage{
scwb_open(path, packs = character(), workspace_root = NULL,
          read_only = FALSE, resume = NULL,
          progress = getOption("scwbClient.progress", TRUE),
          interval = getOption("scwbClient.interval", 30), immutable = FALSE,
          recovery = getOption("scwbClient.recovery", TRUE),
          quiet = getOption("scwbClient.quiet", FALSE))
}
\arguments{
  \item{quiet}{Suppress opening and retention reminders and skip automatic
    recovery hints for this client. Warnings and progress are independent.}
  \item{recovery}{Show recovery hints for uncaught R errors by default.
    Set FALSE to disable hints for this client.}
  \item{path}{Directory of an existing scworkbench bundle.}
  \item{packs}{Trusted installed pack package names or exact operation namespaces to activate. Packs
    already activated in this R process remain available for ordinary
    operations. Import adapters require activation on this client.}
  \item{workspace_root}{Directory for durable sessions, outside the bundle.
    Defaults to the bundle path with \code{.sessions} appended.}
  \item{read_only}{Logical. Prevent execution, promotion and resumption.}
  \item{immutable}{With read_only = TRUE, use TRUE for a finalized, unchanging
    recipient copy. The default FALSE permits committed reads during computation
    on local Linux storage with directory OFD locking and matching core versions.
    Close promptly because an open reader delays publication.}
  \item{progress}{Start a separate read-only progress reporter for operations and publication.
    Set FALSE to disable background reporting.}
  \item{interval}{Seconds between updates to standard error, at least one.}
  \item{resume}{Optional path of a durable active workspace for this bundle.
    Core validates the source and checkpoint.}
}
\value{
A stateful client environment. Treat it and its references as local to
this open client. Save result keys for use with a newly opened bundle.
}
\description{
Expose registered operations as named R functions. Keep the current
durable session handle and return named references to operation outputs.
}
\details{
Opening reports bundle counts, including ingestion runs and current
decisions. After retention, copy the printed \code{wb$get()} call to
retrieve the first selected output in a fresh client. Error hints report
changes in committed artifact, run and decision capsule counts since
opening. Revisions add a capsule. The baseline resets on reopening.
Counts are cached after successful client writes. Unchanged or uncertain
totals are omitted. Error hints show
up to three recent selected outputs from this client. Use
\code{wb$results()} for the full listing and \code{wb$history()} to
check previous runs.

Opening a client at the top level installs a shared error listener by
default. If the first open occurs inside a function or local handler,
call \code{wb$recovery()} at the top level to install the listener.
Hints use snapshot counts and in-memory state. They can appear before
the original error on standard error, including for errors outside the
client. They do not save work or suppress errors.
\code{wb$recovery(FALSE)} or closing this client disables its hints.
The shared listener remains registered.

Call \code{wb$close()} when done. Opening a bundle does not resume a
workspace unless requested. The first calculation starts a durable
session, or continues the one explicitly resumed. Operations accept
exact named arguments. Defaults are evaluated by scworkbench.

If a write is blocked, first check that the bundle is a working copy you
are authorized to modify. Leave a protected source or recipient copy
read-only. On an authorized copy, save the keys of any retained references
you need, then close the reader before opening a writer. For example,
\preformatted{
keys <- wb$keys(refs)
info <- wb$summary()
wb$close()
wb <- scwb_open(info$path, packs = info$activated, read_only = FALSE)
refs <- wb$reopen(keys)
}
If you chose a custom \code{workspace_root}, pass it again. The error
shows the reopen command with that setting and active packs. Select
operations again from \code{wb$ops}. Retained results stay in the bundle
and can also be found with \code{wb$results()} and \code{wb$get(key)}.

A supported matrix, space, model, table, graph, cell vector or cell vector family input can accept a whole
output collection, for example \code{neighbors = nn} instead of
\code{neighbors = nn$neighbors}. One output must satisfy the required role
and contract and all others must be ruled out. For example, pass the whole PCA fit as \code{space = fit} to a neighbor search. On ambiguity, missing evidence
or incompatibility, inspect \code{scwb_selection_error} fields
\code{status}, \code{required} and \code{checks}. Choosing one reference
explicitly still requires runtime validation. For other input kinds,
pass a single named output.
}
\section{Discovery and execution}{
\describe{
  \item{\code{wb$overview()}}{Named list including the summary, total cells,
    retained and unresolved entries, this client's staged entries and session
    states. For a live writer call \code{scwb_status(path)} before opening.
    Local readers can inspect committed results during computation. An
    exclusive publication may require retrying the read. In a dashboard,
    fetch values and close the reader before rendering. If immutable access
    detects WAL sidecars, finalize a writable copy after closing all writers.
    Leave SQLite sidecars intact.}
  \item{\code{wb$summary()}}{Bundle, pack and current workspace information.}
  \item{\code{wb$methods(kind = NULL)}}{List primitive reference methods. See \code{\link{scwb_methods}}.}
  \item{\code{wb$search(query = "", ...)}}{Search operation names, titles and descriptions. Extra named strings require exact capability matches. For
    \code{produces}, \code{from}, \code{explain} and \code{include_deprecated}
    see \link{discovery}.}
  \item{\code{wb$method(operation, format = "text", section = NULL)}}{Print declared scientific assumptions, algorithm, definitions, limitations, capabilities, example and defaults. Use \code{format = "list"} to retrieve the record or \code{NULL} for undeclared methods.
    Select one field with \code{section}, for example \code{"definition"}.
    The returned record preserves its field name.}
  \item{\code{wb$validation(operation, format = "text")}}{Print pack-reported
    evidence. List format returns records or \code{NULL} for unknown evidence.
    These calls do not run the underlying tests.}
  \item{\code{wb$example(operation, from = NULL, format = "text")}}{Show the
    activation template, client call and installed teaching script where
    available. List format returns setup, call, path and script. Nothing runs.}
  \item{\code{wb$status()}, \code{wb$wait()}}{Observe operations as in \code{\link{scwb_status}}.}
  \item{\code{wb$inputs(operation)}}{Return possible inputs by declared kind.
    Use a key with \code{wb$get()} or an imported matrix or space ID directly.
    Type matching alone does not guarantee scientific or lifecycle compatibility.}
  \item{\code{wb$help(operation)}}{Print a signature and return the core interface invisibly.}
  \item{\code{wb$activate(...)}}{Activate trusted installed packs by package name or exact namespace and refresh callable handles. See \link{discovery}.}
  \item{\code{wb$refresh(packs = character())}}{Activate additional packs and
    rebuild the operation functions. Reacquire previously captured functions.}
  \item{\code{wb$ops$namespace$operation(...)}}{Run an operation. Unqualified
    operations appear under \code{core}. Pass a result collection to a supported
    input or select an individual output reference. Outputs use exact names.}
}
}
\section{Import and external fits}{
Use a core build with the external intake SDK and only trusted objects, RDS
files and pack code. Imports and adoption require a writable client with no
active session. Activate packs with \code{packs} on open or via
\code{wb$activate()}. Inspect \code{wb$summary()$activated} for this
client's choices and \code{wb$import_adapters()} for their declarations.
Discovery and activation alone do not run planners.
\describe{
  \item{\code{wb$import_seurat(x, auto = TRUE)}}{Import new cells,
    metadata, an exact counts layer per assay and all reductions from
    a Seurat object or RDS path using SeuratObject 5 or later.}
  \item{\code{wb$import_source(x, source_type, base, auto = TRUE)}}{
    General form. The trusted function \code{base(view)} receives the
    decoded capture and returns named base arguments for
    \code{scworkbench::wb_ingest_apply}, including \code{set_name},
    \code{cell_ids} and a named list of coordinate matrices in \code{spaces}.
    Core supplies bundle and source identity.}
  \item{\code{wb$plan_adoption(source_ref, capture = NULL)}}{
    Reinspect an imported source after activation. Supply the original
    object for memory captures. File imports can reuse a verified file.}
  \item{\code{wb$adopt(source_ref, selection, capture = NULL)}}{
    Pass one complete selection from an inspected candidate. Retry this
    call with the same arguments to reuse an existing receipt without
    importing cells again.}
  \item{\code{wb$adoption_receipts()}, \code{wb$replay_adoption(receipt, capture = NULL)}}{
    Read receipts and check conversion against the original capture.
    Replay does not fit a model.}
}
Imports return \code{counts}, \code{base}, \code{source_ref},
\code{candidates} and the number of newly \code{adopted} fits.
Only a unique compatible candidate may be adopted automatically.
Set \code{auto = FALSE} to review before adopting. Inspect each candidate's
status, message and selection on ambiguity or failure. Base data remain
committed independently of specialist conversion. An in-memory capture
identifies the serialized object without claiming file provenance.
}
\section{Sessions and results}{
\describe{
  \item{\code{wb$sessions()}}{List workspaces in the chosen root.}
  \item{\code{wb$resume(workspace = NULL)}}{Resume an explicit workspace or
    reload the current checkpoint. After a failed execution, inspect the
    original condition and session state before continuing.}
  \item{\code{wb$staged()}}{List outputs in the active session.}
  \item{\code{wb$keys(refs)}, \code{wb$reopen(keys)}}{
    Extract a single retained key or a named character vector from a keep result.
    Save with \code{saveRDS(wb$keys(saved), "keys.rds")}. In a fresh client on
    the same bundle use \code{wb$reopen(readRDS("keys.rds"))}.}
  \item{\code{wb$handoff(required = character())}}{Return and print a review
    of retained, staged and unresolved outputs, decisions and session states.
    Provide a vector of required keys to check availability. This checks
    references only. It does not read every payload or certify the bundle.}
  \item{\code{wb$plan_keep(..., .include = character())}}{
    Preview all staged keys and the selected column without publishing.}
  \item{\code{wb$keep(..., .prefix = NULL, .description = NULL, .include = character(), .warn = TRUE)}}{
    Add exact staged keys with .include. The scwb_unselected_outputs warning
    carries an omitted table. Unselected companions may be retained automatically.
    Use .warn = FALSE after reviewing the plan.
    Retain selected staged references and their required dependencies.
    One unnamed reference returns a retained reference directly when
    \code{.include} is omitted. Pass a whole result as \code{wb$keep(fit)}
    to retain all its outputs under their original names. Whole results,
    named selections, multiple selections and explicit \code{.include}
    return a named collection. Use \code{wb$keep(cluster_markers = markers)}
    to label a reference locally. Repeated references and duplicate labels
    are rejected before publication. Core controls
    publication names and companion outputs. Successful promotion ends the
    active session. Next execution starts a new session.
    On a selection error inspect \code{wb$staged()} and retry retention.
    After reopening, use \code{wb$resume(workspace)} with the reported path,
    then \code{wb$staged()} and \code{wb$get(key)}. If publication may have
    started, inspect history and sessions before resuming. Never retry a
    committed publication.}
  \item{\code{wb$receipt()}}{Publication table from the latest completed keep call.}
  \item{\code{wb$results()}}{List recorded outputs by snapshot, run and
    output. Unresolved rows are available for history inspection only.}
  \item{\code{wb$verify(required = character(), progress = FALSE)}}{Run read-only
    content validation of the saved bundle and check required retained keys.
    See \link{verification} for scope, diagnostics and recovery.}
  \item{\code{wb$get(key)}}{Resolve one exact staged or retained key.}
  \item{\code{wb$data(ref)}}{Retrieve the scientific value. See \code{\link{result_data}} for previews and file export.}
  \item{\code{wb$load(ref)}}{Load a staged primitive, retained artifact
    primitive, retained matrix handle or retained space. A retained 2D
    space is a data frame with cell identifiers and coordinates. Higher
    dimensional spaces are matrices. Multi-fragment matrices may require
    the core fragment-aware getters.}
  \item{\code{wb$schema(method = NULL)}}{Inspect return shapes with \link{scwb_schema}.}
  \item{\code{wb$history(ref = NULL)}}{Run history data frame, or details of one
    reference including \code{wb$history(ref)$run$params}.}
  \item{\code{wb$capsule(name, inputs, script, outputs, purpose, rationale, catalog_review, ...)}}{Register custom figures, tables or reports from retained references or keys. See \link{capsule}.}
  \item{\code{wb$decide(title, rationale, evidence, decided_by, ...)}}{Register
    an immutable decision capsule using retained evidence. Recording and
    revising require a writable client with no active session. See \link{decisions}.}
  \item{\code{wb$revise_decision(current_decision_id, title, rationale, evidence, decided_by, ...)}}{
    Replace a current decision with a complete new submission. See \link{decisions}.}
  \item{\code{wb$decisions(for_result = NULL, include_history = FALSE)}}{List current decisions, include history or filter by retained result.}
  \item{\code{wb$review_decisions()}}{List candidate evidence changes before handoff.}
  \item{\code{wb$resolve_decision(review, action, reason, decided_by, rationale = NULL)}}{Record the review of one candidate. See \link{decisions}.}
  \item{\code{wb$decision(capsule_id)}}{Read a decision with its report and evidence bindings.}
  \item{\code{wb$close()}}{Close this client. Does not publish or discard work.}
}
}
\seealso{\code{\link{discovery}}, \code{\link{visualization}}}
\examples{
\dontrun{
wb <- scwb_open("analysis.bundle", packs = "scwbRepresentation")
wb$search("pca")
wb$help("pca_fit")
fit <- wb$ops$scwbrepresentation$pca_fit(matrix = "rna", n_components = 5L)
saved <- wb$keep(pca = fit$space)
key <- saved$pca$key
wb$close()
reader <- scwb_open("analysis.bundle", read_only = TRUE)
reader$history(reader$get(key))
reader$close()
}
}
