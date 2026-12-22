library(scwbClient)
resolve <- scwbClient:::.resolve_pack
packs <- data.frame(package = c("DemoPack", "Demopack"), namespace = c("one", "two"))
stopifnot(identical(resolve("one", packs), "DemoPack"),
          identical(resolve("Demopack", packs), "Demopack"),
          inherits(try(resolve("ONE", packs), silent = TRUE), "try-error"))
ambiguous <- function(name, packs) {
  err <- tryCatch(resolve(name, packs), error = identity)
  stopifnot(inherits(err, "scwb_ambiguous_pack"), identical(err$candidates, packs$package))
}
ambiguous("demopack", packs)
ambiguous("one", transform(packs, namespace = "one"))
ambiguous("DemoPack", transform(packs, namespace = c("one", "DemoPack")))

# Exercise the optional Networks pack without loading it during discovery.
if (nzchar(system.file("scworkbench", "operation-pack.json", package = "scwbNetworks"))) {
  path <- tempfile()
  scworkbench::wb_close_bundle(scworkbench::wb_init_bundle(path))
  wb <- scwb_open(path, read_only = TRUE)
  before <- "scwbNetworks" %in% loadedNamespaces()
  found <- wb$search("scwbnetworks::graph_communities")
  stopifnot(nrow(found) > 0L, found$package[1] == "scwbNetworks",
            found$namespace[1] == "scwbnetworks", !found$active[1],
            found$activate[1] == 'wb$activate("scwbNetworks")')
  g <- wb$guide(found$operation[1], format = "list")
  stopifnot(g$package == found$package[1], g$namespace == found$namespace[1])
  err <- tryCatch(wb$activate("scwbnetworks", "scwbnetwroks"), error = identity)
  stopifnot(inherits(err, "error"),
            grepl('wb$activate("scwbNetworks")', conditionMessage(err), fixed = TRUE),
            identical(before, "scwbNetworks" %in% loadedNamespaces()),
            !"scwbNetworks" %in% scworkbench::wb_operation_packs()$package)
  wb$activate("scwbnetworks")
  stopifnot(is.function(wb$ops$scwbnetworks$graph_communities))
  wb$refresh(c("SCWBNETWORKS", "scwbNetworks"))
  wb$close()
  wb <- scwb_open(path, packs = "ScWbNeTwOrKs", read_only = TRUE)
  stopifnot(wb$search(found$operation[1], scope = "active")$active[1])
  wb$close()
}

if ("scwbNetworks" %in% scworkbench::wb_operation_packs()$package) {
  wb <- scwb_open(path, read_only = TRUE)
  wb$refresh()
  stopifnot(!length(wb$summary()$activated), !length(wb$import_adapters()))
  wb$activate("scwbnetworks")
  wb$refresh()
  stopifnot(identical(wb$summary()$activated, "scwbNetworks"))
  wb$close()
}
