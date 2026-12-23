library(scwbClient)
counter <- tempfile()
observe <- getFromNamespace(".with_progress","scwbClient")
emit <- getFromNamespace(".wb_progress_units","scworkbench")
local({
  on.exit(unlink(counter))
  observe(list(counter=counter), {
    emit("processed",1,3)
    first <- readLines(counter)
    Sys.sleep(0.05)
    emit("processed",1,3)
    stopifnot(identical(first,readLines(counter)),grepl("processed 1/3 rows at",first))
    emit("processed",2,3)
    stopifnot(grepl("2/3 rows",readLines(counter)))
    emit("published",3,unit="bytes")
    stopifnot(grepl("published 3 bytes at",readLines(counter)))
  })
  stopifnot(identical(observe(list(counter=file.path(tempfile(),"absent")),
    {emit("published",4);TRUE}),TRUE))
})

local({
  clear <- getFromNamespace(".wb_matrix_progress_clear", "scworkbench")
  state <- new.env()
  on.exit(unlink(counter))
  observe(list(counter = counter), {
    state$matrix_progress <- TRUE
    emit("reader a delivered", 1, 3, "features", source = "matrix")
    stopifnot(grepl("reader a delivered 1/3 features", readLines(counter)))
    emit("reader a delivered", 3, 3, "features", source = "matrix")
    stopifnot(grepl("reader a delivered 3/3 features", readLines(counter)))
    clear(state)
    stopifnot(!file.exists(counter))
    state$matrix_progress <- TRUE
    emit("reader b delivered", 2, 4, "cells", source = "matrix")
    stopifnot(grepl("reader b delivered 2/4 cells", readLines(counter)))
    emit("published", 1, unit = "bytes")
    clear(state)
    stopifnot(grepl("published 1 byte", readLines(counter)))
  })
})

local({
  root <- tempfile()
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE))
  row <- data.frame(session_id = "s", run_id = "r", started_at = "t", state = "running")
  read_sample <- function(row) scwbClient:::.with_measurements(row, root)$last_measurement
  file <- file.path(root, ".scwb-sample-a15")
  writeLines(c("s", "r", "t", "counted 9/10 cells"), file)
  stopifnot(identical(read_sample(row), "counted 9/10 cells"),
            is.na(read_sample(transform(row, run_id = "other"))),
            is.na(read_sample(transform(row, session_id = "other"))),
            is.na(read_sample(transform(row, started_at = "other"))),
            is.na(read_sample(transform(row, state = "interrupted"))),
            !length(read_sample(row[0, ])))
  writeLines("partial", file)
  stopifnot(is.na(read_sample(row)))
})
