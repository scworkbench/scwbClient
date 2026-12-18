# A monitoring process must never open the database or try to resume a writer.
.monitor_root <- function(path, workspace_root) {
  if (!.text(path) || !dir.exists(path)) .abort("Supply the directory of an existing bundle.")
  path <- normalizePath(path, mustWork = TRUE)
  if (is.null(workspace_root)) workspace_root <- paste0(path, ".sessions")
  if (!.text(workspace_root)) .abort("Supply a workspace directory.")
  root <- .workspace_path(workspace_root)
  if (identical(path, root) || startsWith(root, paste0(path, "/")))
    .abort("Choose a workspace root outside the bundle.")
  root
}

# Older installations can still use the rest of the client. Never fall back to
# guessing whether a writer is live from a checkpoint or SQLite sidecars.
.monitor_api <- function(name) {
  if (!name %in% getNamespaceExports("scworkbench"))
    .abort("Install a scworkbench build exporting ", name, " to inspect live sessions.")
  getExportedValue("scworkbench", name)
}

scwb_status <- function(path, workspace_root = NULL) {
  root <- .monitor_root(path, workspace_root)
  .monitor_api("wb_session_status")(root)
}

scwb_wait <- function(path, session_id = NULL, timeout = 60, poll = 1, workspace_root = NULL) {
  root <- .monitor_root(path, workspace_root)
  if (is.null(session_id)) {
    sessions <- .monitor_api("wb_session_status")(root)
    ids <- sessions$session_id[sessions$state %in% c("running", "unknown")]
    if (length(ids) != 1L || !.text(ids))
      .abort("Expected one pending operation. Inspect scwb_status() and supply a session_id.")
    session_id <- ids
  }
  .monitor_api("wb_session_wait")(root, session_id, timeout = timeout, poll = poll)
}
