# Exercise the installed operation interfaces on a fresh bundle.
library(scwbClient)
path <- tempfile()
b <- scworkbench::wb_init_bundle(path)
scworkbench::wb_close_bundle(b)
packs <- c("scwbLatent","scwbRepresentation","scwbNetworks","scwbRNA","scwbStatistics",
  "scwbGenePrograms","scwbATAC","scwbTrajectory","scwbReferenceMap")
w <- scwb_open(path,packs=packs,read_only=TRUE)
ops <- w$search(include_deprecated=TRUE)
stopifnot(length(unique(ops$operation)) > 0L)
for (op in unique(ops$operation)) {
  quiet <- capture.output(g <- w$guide(op,format="list"))
  stopifnot(!length(quiet),is.call(g$call),length(parse(text=g$call_text))==1L)
  for (n in names(g$interface$produces))
    stopifnot(grepl(paste0("result$",n),g$call_text,fixed=TRUE))
}
for (op in c("peakvi_fit","umap_fit")) {
  display <- capture.output(g <- w$guide(op))
  for (n in if (op=="umap_fit") c("space_2d","model") else "fit_summary")
    stopifnot(any(grepl(paste0("result$",n),display,fixed=TRUE)))
}
w$close()
cat("Checked",length(unique(ops$operation)),"guides\n")
