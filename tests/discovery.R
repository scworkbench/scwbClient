library(scwbClient)
path <- tempfile()
b <- scworkbench::wb_init_bundle(path)
ids <- paste0("c",1:20)
invisible(scworkbench::wb_define_cells(b,ids,metadata=data.frame(
  cell_id=ids,group=rep(c("a","b"),each=10L))))
z <- cbind(one=1:20,two=21:40)
rownames(z) <- ids
invisible(scworkbench::wb_add_space(b,"test",z))
m <- matrix(as.double(1:20),1,dimnames=list("signal",ids))
if (requireNamespace("BPCells",quietly=TRUE)) invisible(scworkbench::wb_attach_matrix(b,"counts",m[,1:10,drop=FALSE],
  feature_type="gene",cell_ids=ids[1:10]))
scworkbench::wb_close_bundle(b)
wb <- scwb_open(path,read_only=TRUE)
stopifnot(nrow(wb$suggest(limit=Inf))==nrow(wb$search(scope="active")),
          nrow(wb$suggest(query="no-such-method"))==0L,
          nrow(wb$suggest(limit=1))==1L,
          inherits(try(wb$suggest(limit=0),silent=TRUE),"try-error"))
if (requireNamespace("ggplot2",quietly=TRUE) && requireNamespace("BPCells",quietly=TRUE)) {
  p <- wb$plot("test",matrix="counts",features="signal",dims=2:1)
  stopifnot(sum(is.na(p$data$value))==10L,all(p$data$x==p$data$y+20))
  dp <- wb$dotplot("counts","signal","group")
  stopifnot(identical(as.numeric(dp$data$measured),c(10,0)),
            dp$data$mean[1]==5.5,is.na(dp$data$mean[2]),is.na(dp$data$percent[2]))
  invisible(ggplot2::ggplot_build(dp))
  stopifnot(inherits(try(wb$plot("test",dims=c(1,1)),silent=TRUE),"try-error"))
}
wb$close()
stopifnot(!dir.exists(paste0(path,".sessions")))

# Two packs with the same short name must require a deliberate choice.
ctx <- list(closed = FALSE, pid = Sys.getpid(), registry = scwbClient:::.registry(),
            specs = list("one::normalize" = 1L, "two::normalize" = 2L))
amb <- tryCatch(scwbClient:::.find_op(ctx, "normalize"), error = identity)
stopifnot(inherits(amb, "scwb_ambiguous_operation"),
          identical(amb$candidates, names(ctx$specs)),
          grepl('wb$guide("one::normalize"', conditionMessage(amb), fixed = TRUE),
          identical(scwbClient:::.find_op(ctx, "two::normalize"), 2L))

# Display scientific roles only when the installed contract provides them.
spec <- list(op_name = "demo::score", description = "Score signatures",
             params = list(list(name = "features", type = "list", required = TRUE)))
plain <- capture.output(scwbClient:::.help_op(spec))
spec$scientific_arguments <- list(features = list(role = "feature_groups",
    scope = "matrix", origin = "manual", forms = c("vector", "named list")))
shown <- capture.output(scwbClient:::.help_op(spec))
stopifnot(!any(grepl("Scientific arguments", plain, fixed = TRUE)),
          any(grepl("features (feature_groups, scope matrix, origin manual) vector or named list",
                    shown, fixed = TRUE)))

# Pack-defined columns are discoverable before running the operation.
spec$produces <- list(scores = list(primitive_kind = "obs_table", durability_role = "result",
  columns = list(score = list(name = "score", type = "double",
                             description = "Mean signal", when = "signal available"))))
shown <- capture.output(scwbClient:::.help_op(spec))
compact <- capture.output(scwbClient:::.compact_guide(list(
  interface = spec, active = TRUE, outputs = spec$produces, call_text = "demo()")))
stopifnot(any(grepl("score (double) Mean signal [signal available]", shown, fixed = TRUE)),
          any(grepl("$scores columns score?", compact, fixed = TRUE)))
