# Exercise the blocking client in a child so that its real stderr is captured.
if (!length(commandArgs(TRUE))) {
  run <- function(mode) {
    log <- tempfile()
    code <- system2(file.path(R.home("bin"), "Rscript"),
      c("--vanilla","tools/progress.R",mode), stdout=log, stderr=log)
    text <- readLines(log)
    if (code != 0L) stop(paste(text, collapse="\n"))
    updates <- grep("^\\[scwb\\]", text, value=TRUE)
    if (mode == "on") stopifnot(any(grepl("metadata_cell_vector | executing", updates, fixed=TRUE)),
                              any(grepl("elapsed", updates)))
    else stopifnot(!length(updates))
  }
  run("on")
  run("off")
  cat("PASS periodic output, opt-out and cleanup\n")
  quit(save="no")
}
library(scwbClient)
library(scworkbench)
b<-wb_init_bundle(path<-tempfile())
invisible(wb_define_cells(b,paste0("c",1:3),metadata=data.frame(cell_id=paste0("c",1:3),group=c("a","b","a"))))
wb_close_bundle(b)
trace(scworkbench:::.wb_runner_metadata_cell_vector,tracer=quote(Sys.sleep(5)),print=FALSE)
w<-scwb_open(path,interval=1,progress=commandArgs(TRUE)[1]=="on")
before <- ps::ps_children()
r<-w$ops$core$metadata_cell_vector(source_column="group",vector_name="condition",min_cells=1L)
print(w$handoff())
s<-w$keep(r$vector)
print(w$handoff(c(w$keys(s),"bad")))
w$close()
stopifnot(length(ps::ps_children()) == length(before))
