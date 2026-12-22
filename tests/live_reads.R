# Linux working readers share committed state, immutable recipients do not.
library(scwbClient)
library(scworkbench)
if (identical(Sys.info()[["sysname"]], "Linux")) local({
  dir <- tempfile()
  b <- wb_init_bundle(dir)
  ids <- paste0("cell", 1:20)
  expected <- setNames(rep(c("control", "treatment"), 10L), ids)
  wb_define_cells(b, ids, metadata = data.frame(cell_id=ids, group=unname(expected)))
  wb_close_bundle(b)
  w <- scwb_open(dir, progress=FALSE)
  out <- w$ops$core$metadata_cell_vector(source_column="group", vector_name="condition")
  key <- w$keep(condition=out$vector)$condition$key
  w$close()

  # A separate worker stages another operation. The original bundle has a
  # committed WAL frame and an uncommitted change throughout the export.
  job <- tempfile(fileext=".R")
  ready <- tempfile()
  writeLines(c(
    'library(scworkbench); library(scwbClient); a <- commandArgs(TRUE)',
    'w <- scwb_open(a[1], progress=FALSE)',
    's <- w$ops$core$metadata_cell_vector(source_column="group",vector_name="unpublished")',
    'b <- wb_open_bundle(a[1]); con <- b$con',
    'stopifnot(DBI::dbGetQuery(con,"PRAGMA journal_mode=WAL")[[1]]=="wal")',
    'DBI::dbExecute(con,"CREATE TABLE live_test AS SELECT 1 AS value")',
    'DBI::dbBegin(con); DBI::dbExecute(con,"UPDATE live_test SET value=2")',
    'file.create(a[2]); for (i in 1:600) { if (!file.exists(a[2])) break; Sys.sleep(0.1) }',
    'DBI::dbRollback(con); DBI::dbExecute(con,"DROP TABLE live_test")',
    'wb_close_bundle(b);w$close()'),job)
  p <- processx::process$new(file.path(R.home("bin"), "Rscript"),
    c("--vanilla", job, dir, ready), stderr="")
  on.exit(if (p$is_alive()) p$kill())
  for (i in 1:600) {
    if (file.exists(ready) || !p$is_alive()) break
    Sys.sleep(0.1)
  }
  stopifnot(file.exists(ready),p$is_alive())
  reject <- function(expr, pattern) {
    e <- tryCatch({force(expr);NULL},error=identity)
    stopifnot(inherits(e,"error"),grepl(pattern,conditionMessage(e)))
  }
  reject(scwb_open(dir,read_only=TRUE,immutable=TRUE),"WAL")
  r <- scwb_open(dir,read_only=TRUE)
  d <- wb_open_bundle(dir,read_only=TRUE,immutable=FALSE)
  stopifnot(DBI::dbGetQuery(d$con,"SELECT value FROM live_test")[[1]]==1,
    identical(r$data(r$get(key)),expected), nrow(r$staged())==0)
  reject(DBI::dbExecute(d$con,"DELETE FROM live_test"),"readonly|read.only")
  reject(r$ops$core$metadata_cell_vector(source_column="group",vector_name="x"),"read-only")
  f <- tempfile(fileext=".csv")
  r$export(r$get(key),f)
  stopifnot(identical(read.csv(f)$value,unname(expected)))
  wb_close_bundle(d)
  acquire <- getFromNamespace(".wb_bundle_writer_lock_acquire","scworkbench")
  release <- getFromNamespace(".wb_bundle_writer_lock_release","scworkbench")
  # Check the writer reservation first, then reader exclusion after the peer exits.
  reject(acquire(dir,timeout_seconds=0),"SESSION_WRITER_RESERVED")
  stopifnot(p$is_alive()); unlink(ready); p$wait(30000)
  stopifnot(p$get_exit_status()==0L)
  reject(acquire(dir,timeout_seconds=0),"Close readers")
  stopifnot(!wb_bundle_writer_lock_info(dir)$locked)
  r$close()
  lock <- acquire(dir)
  reject(scwb_open(dir,read_only=TRUE),"Retry")
  release(lock)
  b <- wb_open_bundle(dir)
  stopifnot(wb_finalize_recipient_bundle(b)$ready)
  wb_close_bundle(b)
  r <- scwb_open(dir,read_only=TRUE,immutable=TRUE)
  stopifnot(identical(r$data(r$get(key)),expected)); r$close()
  stopifnot(wb_recipient_readiness(dir)$ready)
  rollback <- file.path(dir,"db","app.sqlite-journal")
  stopifnot(file.create(rollback), !wb_recipient_readiness(dir)$ready)
  reject(scwb_open(dir,read_only=TRUE,immutable=TRUE),"rollback journal")
  message("PASS live export, rollback isolation, writer guard and immutable recipient")
})
