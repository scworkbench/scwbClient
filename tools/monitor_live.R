# Two real R processes. Exercise the public client while the child holds
# a session operation lock, then verify the saved table from a third handle.
library(scwbClient)
path <- tempfile()
b <- scworkbench::wb_init_bundle(path)
ids <- paste0("c",1:400)
invisible(scworkbench::wb_define_cells(b,ids))
set.seed(527)
z <- matrix(rnorm(400*5),400,dimnames=list(ids,NULL))
invisible(scworkbench::wb_add_space(b,"latent",z))
scworkbench::wb_close_bundle(b)
script <- tempfile(fileext=".R")
writeLines(c(
  'path <- commandArgs(TRUE)[1]',
  'wb <- scwbClient::scwb_open(path, packs="scwbRepresentation")',
  'ids <- paste0("c",1:400)',
  'nn <- wb$ops$scwbrepresentation$knn_neighbors(space="latent",query_cells=ids,',
  '  candidate_cells=ids,k=8L,include_query=TRUE,backend="rann_exact")',
  'saved <- wb$keep(members=nn$neighbors)',
  'wb$close()',
  'writeLines(saved$members$key,paste0(path,".key"))'), script)
log <- tempfile()
system2(file.path(R.home("bin"),"Rscript"),c("--vanilla",shQuote(script),shQuote(path)),
        stdout=log,stderr=log,wait=FALSE)
deadline <- Sys.time()+120
repeat {
  observed <- scwb_status(path)
  if (any(observed$state=="running" & !is.na(observed$op_name))) break
  if (file.exists(paste0(path,".key")) || Sys.time()>deadline)
    stop("Missed operation. ",paste(readLines(log),collapse="\n"))
  Sys.sleep(0.05)
}
stopifnot(nrow(observed)==1L, observed$owner_status=="live",
          observed$op_name=="scwbrepresentation::knn_neighbors")
idle <- scwb_wait(path,session_id=observed$session_id,timeout=60,poll=0.1)
stopifnot(!idle$timed_out,!idle$state %in% c("interrupted","unknown","running"))
while (!file.exists(paste0(path,".key")) && Sys.time()<deadline) Sys.sleep(0.1)
if (!file.exists(paste0(path,".key"))) stop(paste(readLines(log),collapse="\n"))
wb <- scwb_open(path,read_only=TRUE)
ref <- wb$get(readLines(paste0(path,".key")))
stopifnot(nrow(wb$data(ref))==3200L)
wb$close()
cat("PASS cross-process observation, wait, retention and retrieval\n")
