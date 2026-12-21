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
wb_close_bundle(b)
wb <- scwb_open(path,packs="scwbRepresentation")
stopifnot(!nrow(wb$decisions()))
fit <- wb$ops$scwbrepresentation$pca_fit(matrix="rna",n_components=5L,seed=1L)
reject(wb$decide("test","test",fit$space,"A"),"wb$keep")
s <- wb$keep(space=fit$space, loadings=fit$loadings, other=fit$fit_summary)
reject(wb$decide("test","test",list(),"A"),"at least one")
reject(wb$decide("test","test",list(s$space,s$space),"A"),"Repeated")
note <- wb$decide("Use five dimensions","Review of loadings.\nQuoted \"test\" and β.",
   list(s$space,s$loadings), "Reviewer", recorded_by="Analyst", decided_at="2026-12-18",
   alternatives="Four dimensions", uncertainty="Depth effects")
id <- note$capsule_id
repeat_note <- function(evidence = list(s$space$key,s$loadings$key),
                        actor = "Reviewer", uncertainty = "Depth effects", supersedes = NULL)
  wb$decide("Use five dimensions",note$description, evidence, actor, recorded_by="Analyst",
            decided_at="2026-12-18", alternatives="Four dimensions",
            uncertainty=uncertainty, supersedes=supersedes)
stopifnot(identical(wb$decisions()$rationale, note$description),
          identical(repeat_note(),note),
          identical(repeat_note(supersedes=id)$capsule_id,id),
          nrow(wb$decisions(include_history=TRUE))==1L)
reject(repeat_note(actor="Different"),"already exists")
reject(repeat_note(uncertainty="New"),"already exists")
reject(repeat_note(list(s$space,s$other)),"already exists")
reject(repeat_note(list(map=s$space,s$loadings)),"already exists")
reject(repeat_note(list(s$loadings,s$space)),"already exists")
stopifnot(nrow(note$inputs)==2L, nrow(wb$decisions(s$loadings))==1L,
  nrow(wb$decisions(s$space$key))==1L,!nrow(wb$decisions(s$other)))
reject(wb$decide("Use five dimensions","test",s$space,"A"),"already exists")
reject(wb$decide("New","test",s$space,"A",correction_of="bogus"),"Unknown decision")
second <- wb$decide("Review dimensions","Check a second fit.",s$space,"Reviewer",correction_of=id)
stopifnot(second$relationships$related_capsule_id==id,
  second$relationships$relationship_type=="correction_of",nrow(wb$overview()$decisions)==2L)
wb$close()
reject(wb$decisions(),"closed")
b <- wb_open_bundle(path)
# Reproduce the report from this fixture's trusted generated source in isolation.
local({
  tmp <- tempfile()
  dir.create(tmp)
  old <- setwd(tmp)
  on.exit(setwd(old))
  sys.source(wb_capsule_script_path(b, id), envir = new.env(parent = baseenv()))
  stopifnot(identical(unname(tools::md5sum("decision.md")),
                      unname(tools::md5sum(wb_capsule_output_path(b, id, "decision")))))
})
stopifnot(wb_finalize_recipient_bundle(b)$ready)
wb_close_bundle(b)
reader <- scwb_open(path,read_only=TRUE)
reject(reader$decisions(s$space),"this client")
reject(reader$decide("test","test",s$space,"A"),"read-only")
result <- reader$get(s$loadings$key)
stopifnot(identical(reader$decisions(result)$capsule_id,id))
full <- reader$decision(id)
stopifnot(identical(full$rationale,note$description),
          identical(full$fields$uncertainty,"Depth effects"),
          identical(full$capsule_rationale,note$capsule_rationale),
          identical(full$fields,note$fields),identical(full$rationale,note$rationale),
          grepl("Depth effects",full$reports$decision),grepl("β",full$reports$decision),
  grepl(result$key,full$reports$decision,fixed=TRUE),full$created_by=="Analyst",
  identical(note$inputs,full$inputs))
reader$close()
stopifnot(wb_bundle_validation_report(path,"recipient")$ok)
# Exercise graph and partition evidence directly. Core guides are pack-neutral.
wb <- scwb_open(path, packs=c("scwbRepresentation","scwbNetworks"))
space <- wb$get(s$space$key)
nets <- wb$ops$scwbnetworks
nn <- wb$ops$scwbrepresentation$knn_neighbors(space=space, k=20L,
  include_self=FALSE, backend="rann_exact")
g <- nets$graph_from_neighbors(neighbors=nn, k=20L,
  symmetrize="union", weighting="inverse_distance")
cl <- nets$graph_communities(source=g, weight_attribute="weight",
  resolution=1.2, iterations=2L, seed=4L)
groups <- nets$communities_to_cells(memberships=cl, space=space)$clusters
saved <- wb$keep(graph=g$result, groups=groups, memberships=cl$memberships,
  communities=cl$communities, summary=cl$run_summary)
wb$export(saved$graph, tempfile(fileext=".tsv.gz"))
partition <- wb$decide("Keep the current partition for review",
  "Compare a second resolution on this same weighted graph.",
  list(graph=saved$graph, partition=saved$groups), "Tutorial analyst",
  uncertainty="Population exclusions still need review.")
stopifnot(nrow(wb$decisions(saved$graph))==1L,
  identical(wb$decisions(saved$groups),wb$decisions(saved$graph)))
title <- "Use five dimensions"
reject(wb$decide(title,"test",space,"A"),id)
reject(wb$decide(title,"test",space,"A",correction_of=id,supersedes=id),"either")
rev <- wb$decide(title,"Updated evidence",space,"A",supersedes=id)
retry <- function(pre) wb$decide(title,"Updated evidence",space,"A",supersedes=pre)
stopifnot(retry(id)$capsule_id==rev$capsule_id, retry(rev$capsule_id)$capsule_id==rev$capsule_id)
reject(wb$decide(title,"test",space,"A",supersedes=id),"already superseded")
reject(wb$decide(title,"test",space,"A"),rev$capsule_id)
latest <- wb$decide(title,"Second revision",space,"B",supersedes=rev$capsule_id)
reject(retry(id),"already superseded")
stopifnot(!nrow(wb$decisions(s$loadings$key)),
          identical(wb$decisions(s$loadings$key,include_history=TRUE)$capsule_id,id),
          identical(wb$handoff()$decisions,wb$decisions()),
          wb$decision(id)$superseded_by==rev$capsule_id,
          wb$decision(rev$capsule_id)$superseded_by==latest$capsule_id,
          wb$decision(latest$capsule_id)$title==title,
          wb$decision(second$capsule_id)$status=="current",
          identical(wb$decision(id)$inputs,full$inputs))
wb$close()
b <- wb_open_bundle(path)
stopifnot(wb_finalize_recipient_bundle(b)$ready)
wb_close_bundle(b)
stopifnot(wb_bundle_validation_report(path,"recipient")$ok)
cat("PASS decision capsules, evidence retrieval, corrections and recipient validation\n")
