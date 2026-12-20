library(scworkbench)
library(scwbClient)
reject <- function(expr, pattern) {
  msg <- tryCatch({force(expr); ""}, error = conditionMessage)
  if (!grepl(pattern, msg, fixed = TRUE)) stop("Expected ",pattern," got ",msg)
}
path <- tempfile()
b <- wb_init_bundle(path)
set.seed(37)
ids <- paste0("cell",1:40)
invisible(wb_define_cells(b,ids))
invisible(wb_attach_matrix(b,"rna",matrix(rpois(40*40,4),40,40,
  dimnames=list(paste0("G",1:40),ids)),feature_type="gene"))
invisible(wb_attach_matrix(b,"independent",matrix(rpois(40*40,5),40,40,
  dimnames=list(paste0("G",1:40),ids)),feature_type="gene"))
wb_close_bundle(b)
wb <- scwb_open(path,packs="scwbRepresentation")
stopifnot(!nrow(wb$decisions()))
fit <- wb$ops$scwbrepresentation$pca_fit(matrix="rna",n_components=5L,seed=1L)
reject(wb$decide("test","test",fit$space,"A"),"wb$keep")
s <- wb$keep(space=fit$space, loadings=fit$loadings, other=fit$fit_summary)
a <- wb$decide("Keep the original branch","Original analysis",list(map=s$space),"Ana")
b <- wb$decide("Choose a map","Original basis",list(map=s$space),"Ana")
d <- wb$decide("Check dimensions","Check fit",list(map=s$space,loadings=s$loadings),"Ana")
# A current decision plus an unrelated retention produces no matching rows.
unrelated <- wb$ops$scwbrepresentation$pca_fit(matrix="independent",n_components=5L,
                                               seed=1L,space_id_out="independent_pca")
quiet <- capture.output(independent <- wb$keep(space=unrelated$space,loadings=unrelated$loadings,
                                 other=unrelated$fit_summary), type="message")
empty <- wb$review_decisions()
stopifnot(!any(grepl("Decision review unavailable|current decision",quiet)),
          nrow(empty)==0L, all(vapply(empty,is.character,logical(1))),
          identical(wb$handoff()$decision_reviews,empty))
fit <- wb$ops$scwbrepresentation$pca_fit(matrix="rna",n_components=4L,seed=2L,space_id_out="second_pca")
msg <- capture.output(two <- wb$keep(space=fit$space,loadings=fit$loadings,other=fit$fit_summary),
                      type="message")
rows <- wb$review_decisions()
print(rows)
stopifnot(nrow(rows)==4L,sum(rows$candidate==two$space$key)==3L,
          sum(rows$original==s$space$key)==3L,identical(wb$handoff()$decision_reviews, rows),
          any(grepl("review_decisions",msg)))
one <- function(x) rows[rows$capsule_id==x$capsule_id & rows$evidence=="map",]
reject(wb$resolve_decision(rows,"preserve","test","Me"),"one row")
bad <- one(a)
bad$candidate <- two$loadings$key
reject(wb$resolve_decision(bad,"preserve","test","Me"),"Stale")
p <- wb$resolve_decision(one(a),"preserve","Independent branch","Ana")
reject(wb$resolve_decision(one(a),"preserve","again","Me"),"Stale")
stopifnot(nrow(wb$review_decisions())==3L, nrow(p$inputs)==2,
          wb$decision(a$capsule_id)$status=="current",
          p$relationships$relationship_type=="preserves")
r <- wb$resolve_decision(one(b),"reaffirm","The interpretation holds","Ben")
reject(wb$resolve_decision(one(b),"reaffirm","again","Me"),"Stale")
v <- wb$resolve_decision(one(d),"revise","Fewer dimensions","Ben","Use four dimensions")
left <- wb$review_decisions()
stopifnot(nrow(left)==1L, left$capsule_id==v$capsule_id, left$candidate==two$loadings$key)
invisible(wb$resolve_decision(left,"preserve","Keep original loadings for comparison","Ben"))
wb$close()
b0 <- wb_open_bundle(path)
stopifnot(wb_finalize_recipient_bundle(b0)$ready)
wb_close_bundle(b0)
stopifnot(wb_bundle_validation_report(path,"recipient")$ok)
reader <- scwb_open(path,read_only=TRUE)
stopifnot(!nrow(reader$review_decisions()), !nrow(reader$handoff()$decision_reviews),
          identical(reader$decisions(s$space$key)$capsule_id,a$capsule_id),
          setequal(reader$decisions(two$space$key)$capsule_id,c(r$capsule_id,v$capsule_id)),
          identical(reader$decision(a$capsule_id)$preserved_branches[[1]]$capsule_id,p$capsule_id),
          grepl("Original basis",reader$decision(r$capsule_id)$reports$decision),
          grepl("Use four dimensions",reader$decision(v$capsule_id)$reports$decision))
reader$close()
cat("PASS decision review, preserve, reaffirm, revise and read-only handoff\n")
