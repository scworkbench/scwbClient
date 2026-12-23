\name{scwb_status}
\alias{scwb_status}
\alias{scwb_wait}
\title{Inspect a background operation from another process}
\description{Read durable session metadata without opening the bundle or attempting recovery. Requires a core installation with live session monitoring.}
\usage{
scwb_status(path, workspace_root = NULL)
scwb_wait(path, session_id = NULL, timeout = 60, poll = 1,
          workspace_root = NULL)
}
\arguments{
\item{path}{Directory of an existing bundle.}
\item{workspace_root}{The same durable workspace parent used by the writer.
The default appends \code{.sessions} to the normalized bundle path. If multiple
bundles share a custom root, results cover that entire root.}
\item{session_id}{A session identifier from the status table. If omitted,
exactly one running or unknown session must exist in the root.}
\item{timeout}{Maximum wait in seconds. Use zero for a single observation.}
\item{poll}{Positive interval in seconds between observations.}
}
\value{A data frame of session snapshots. The wait function returns the selected
session row with a logical \code{timed_out} field.}
\details{
The phase column reports executing, validating or checkpointing during a run.
The last_activity field records the latest phase transition or checkpoint.
It can remain unchanged throughout training.
The status function also returns \code{last_measurement}, the latest
timestamped sample from the running operation at the last heartbeat.
It is missing when progress is off or no sample is available. These units
describe individual phases and do not estimate the time remaining.
Use \code{scwb_status(path)} from another process during a long calculation.
With an existing client, \code{wb$status()} and \code{wb$wait(session_id, timeout, poll)}
observe its workspace root. After observing the expected operation, wait for
its session to leave the running or unknown state. The writer may still be
retaining results or starting the next operation. Confirm process exit and
saved keys before retrying. An unknown writer may be running on another host.
Do not recover a lock solely because a wait timed out.
}
