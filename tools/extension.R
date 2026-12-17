# Install a previously unknown SDK template pack in a temporary R library.
library(scwbClient)
library(scworkbench)
lib <- tempfile("packs")
dir.create(lib)
.libPaths(c(lib, .libPaths()))
p <- wb_operation_pack_scaffold(tempfile("newpack"), "scwbClientFixture",
      "clientfixture", "SDK Author", "sdk@example.org")
status <- system2(file.path(R.home("bin"),"R"),c("CMD","INSTALL","-l",lib,p$path))
stopifnot(status == 0L)
path <- tempfile()
f <- wb_operation_pack_sdk_matrix_fixture(path, "fragmented")
wb_close_bundle(f$bundle)
wb <- scwb_open(path)
stopifnot(nrow(wb$search("clientfixture"))==0)
wb$refresh("scwbClientFixture")
stopifnot(nrow(wb$search("clientfixture"))==1)
scaled <- wb$ops$clientfixture$scale_matrix(
  matrix=f$source, features=f$features[c(3L,1L)], cell_set=f$cell_set,
  min_cells=1L, output_matrix_id="scaled", chunk_size=2L)
print(wb$keep(scaled$matrix))
wb$close()
b <- wb_open_bundle(path,read_only=TRUE)
actual <- as.matrix(wb_slice(b,"scaled",features=f$features[c(3L,1L)],cells=f$selected))
expected <- f$values[f$features[c(3L,1L)], f$selected, drop=FALSE]*2+1
stopifnot(identical(actual,expected))
wb_close_bundle(b)
cat("PASS SDK fixture, discovered after opening, read via core alone\n")
