library(scwbClient)
field <- getFromNamespace(".family_field","scwbClient")
spec <- getFromNamespace(".family_spec","scwbClient")
methods_for <- getFromNamespace(".family_methods","scwbClient")

meta <- list(unit="rank")
ids <- c("c2","c1","c2")
keys <- c("b","b","a")
scores <- scworkbench::wb_prim_cell_vector_family(keys,ids,c(9,NA,0),meta=meta)
rect <- scworkbench::wb_prim_cell_vector_family(c("b","a"),c("c2","c1"),matrix(1:4,2L))
rel <- scworkbench::wb_prim_relation_family(keys,ids,weight=c(.1,NA,0),distance=c(1,2,3))
p <- scworkbench::wb_prim_path_2d_family(keys,c(2L,1L,1L),1:3,4:6)
sp <- scworkbench::wb_prim_space_path_family(c("Z","Z","A"),rep("q",3),rep(1L,3),c(1,2,1),c(4,3,7))
model <- scworkbench::wb_prim_model_ref("out","in","example")
for (obj in list(scores,rect,rel,p,sp,model)) {
  # Listing capabilities cannot require a live bundle or load any data.
  all_methods <- methods_for(NULL, list(kind=obj$kind))
  stopifnot(identical(names(all_methods), names(spec(obj$kind))),
            all(vapply(all_methods,is.function,logical(1))))
}
stopifnot(!length(methods_for(NULL,list(kind="matrix"))),
  identical(field(scores,"keys"), c("b","a")),
  identical(field(scores,"cells"), c("c2","c1")),
  identical(field(scores,"values"),c(9,NA,0)),
  identical(field(scores,"value_type"),"continuous"),
  identical(field(scores,"metadata"),meta),
  identical(dimnames(field(rect,"values")), list(c("b","a"),c("c2","c1"))),
  identical(field(rel,"weights"),c(.1,NA,0)),
  identical(field(rel,"distances"),c(1,2,3)),is.null(field(rel,"values")),
  identical(field(p,"points")$point,c(2L,1L,1L)),
  identical(field(sp,"paths"),data.frame(space_id=c("Z","A"),path_id=c("q","q"))),
  identical(field(sp,"path_ids"),"q"),
  identical(field(sp,"points")$value,c(4,3,7)),
  identical(field(model,"engine"),"example"),identical(field(model,"in_space_id"),"in"))

# Only core fields can supply the ordered axis and registered capture.
model$cells <- model$cell_id <- "unverified"
stopifnot(identical(field(model, "metadata"), list()),
  is.null(field(model, "cells")), is.null(field(model, "source_ref")))
model$meta <- list(label = "example", enabled = TRUE, count = 2L, threshold = 1.0)
model$fitted_cell_ids <- c("c2", "c1")
model$model_source_ref <- list(source_id = "capture", sha256 = strrep("a", 64))
stopifnot(identical(field(model, "metadata"), model$meta),
  identical(field(model, "cells"), model$fitted_cell_ids),
  identical(field(model, "source_ref"), model$model_source_ref),
  all(c("metadata", "cells", "source_ref") %in% scwb_methods("model_ref")$method))
