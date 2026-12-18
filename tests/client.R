library(scwbClient)
root <- tempfile("client")
dir.create(root)
path <- file.path(root, "analysis.bundle")
b <- scworkbench::wb_init_bundle(path)
invisible(scworkbench::wb_define_cells(b,paste0("c",1:20)))
scworkbench::wb_close_bundle(b)
reject <- function(expr, pattern) {
  msg <- tryCatch({force(expr); ""},error=conditionMessage)
  stopifnot(grepl(pattern,msg,fixed=TRUE))
}
wb <- scwb_open(path, read_only=TRUE)
stopifnot(is.environment(wb), !dir.exists(paste0(path,".sessions")),
          nrow(wb$staged()) == 0L, nrow(wb$search()) > 0L)
view <- wb$overview()
stopifnot(view$cells == 20L, !nrow(view$staged), !nrow(view$sessions),
          !nrow(wb$search(produces="nonexistent")),
          is.null(wb$validation("cell_set_derive",format="list")),
          any(grepl("unknown",capture.output(wb$validation("cell_set_derive")))),
          is.call(wb$example("cell_set_derive",format="list")$call))
reject(wb$search(produces=c("space","matrix")),"primitive")
reject(wb$search(explain=NA),"TRUE or FALSE")
op <- wb$ops$core$cell_set_derive
stopifnot(is.function(op))
reject(op("all"),"exact")
reject(op(min_c=1L),"exact")
reject(op(),"read-only")
reject(wb$resume(),"read-only")
reject(wb$get("bad"),"key")
wb$refresh()
reject(op(),"Obsolete")
wb$close()
reject(wb$summary(),"closed")
wb$close()
stopifnot(!dir.exists(paste0(path,".sessions")))
reject(scwb_open(path, workspace_root=file.path(path,"sessions")),"outside")
if (.Platform$OS.type == "unix") {
  link <- file.path(root,"alias")
  if (file.symlink(path,link))
    reject(scwb_open(path, workspace_root=file.path(link,"sessions")), "outside")
}
