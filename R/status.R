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
  .with_measurements(.monitor_api("wb_session_status")(root), root)
}

.with_measurements <- function(rows, root) {
  rows$last_measurement <- rep(NA_character_, nrow(rows))
  active <- which(rows$state == "running" & !is.na(rows$run_id) & !is.na(rows$started_at))
  if (!length(active)) return(rows)
  files <- list.files(root, pattern = "^[.]scwb-sample-[[:xdigit:]]+$",
                      full.names = TRUE, all.files = TRUE)
  for (path in files) {
    sample <- tryCatch(suppressWarnings(readLines(path, n = 5L, warn = FALSE)),
                       error = function(e) NULL)
    if (length(sample) != 4L) next
    i <- active[which(rows$session_id[active] == sample[1] &
                      rows$run_id[active] == sample[2] & rows$started_at[active] == sample[3])]
    if (length(i) == 1L) rows$last_measurement[i] <- sample[4]
  }
  rows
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
