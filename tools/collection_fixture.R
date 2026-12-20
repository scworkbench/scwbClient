# Install tests/fixtures/table-source from scwbNetworks before this optional check.
library(scwbClient)
path <- tempfile()
ids <- paste0("cell",1:12)
b <- scworkbench::wb_init_bundle(path)
invisible(scworkbench::wb_define_cells(b,ids))
set.seed(22)
invisible(scworkbench::wb_add_space(b,"latent",matrix(rnorm(36),12,dimnames=list(ids,NULL))))
scworkbench::wb_close_bundle(b)
wb <- scwb_open(path,packs=c("scwbNetworks","scwbTableFixture"),progress=FALSE)
outputs <- wb$ops$tablefixture$produce(space="latent")
graph <- wb$ops$scwbnetworks$graph_from_neighbors
before <- wb$staged()
err <- tryCatch(graph(neighbors=outputs,k=3L),scwb_selection_error=identity)
print(err$checks)
stopifnot(err$status=="unknown", identical(before,wb$staged()),
          identical(err$checks$candidate[err$checks$status=="compatible"],"alternate"),
          identical(err$checks$candidate[err$checks$status=="unknown"],"wrongrole"),
          !wb$summary()$paused)
g <- graph(neighbors=outputs$alternate,k=3L)
stopifnot(wb$history(g$result)$run$inputs$user_inputs$neighbors$output=="alternate")
wb$close()
cat("PASS uncertain sibling blocks inference and explicit choice works\n")
