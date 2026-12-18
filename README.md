# scwbClient

Start with `scwbClient::scwb_help()` before opening a bundle. Use `scwbClient::scwb_help("import")` for a new data file, `scwbClient::scwb_help("continue")` for saved results or `scwbClient::scwb_help("sessions")` for unfinished work. These guides ship with current core.

An R client for working with an existing scworkbench bundle. Activated packs supply callable functions. The client maintains a durable session, and core records the operations and dependencies.

## Install

Use R 4.1 or later with scworkbench 0.1.14 or later. Install the operation packs you want to use separately. From a source checkout run the following command in an environment containing that version of core.

```sh
R CMD INSTALL .
```

The example requires scwbRNA and scwbRepresentation, an existing matrix named `rna` and enough cells and features for five PCA dimensions. For a self-contained synthetic example run `Rscript tools/integration.R` after installation.

## Fit a map

```r
library(scwbClient)
wb <- scwb_open("example.bundle", packs = c("scwbRNA", "scwbRepresentation"))
wb$summary()
wb$search("pca")
wb$help("pca_fit")
wb$inputs("pca_fit")

rna <- wb$ops$scwbrna
rep_ops <- wb$ops$scwbrepresentation
norm <- rna$matrix_log_normalize(matrix = "rna", output_matrix_id = "logrna")
fit <- rep_ops$pca_fit(matrix = norm$matrix, n_components = 5L, seed = 1L)
map <- rep_ops$umap_fit(space = fit$space, dims = 1:5,
                         n_neighbors = 10L, seed = 41L)
wb$staged()
saved <- wb$keep(pca = fit$space, map = map$space_2d)
wb$receipt()
map_key <- saved$map$key
```

Use exact argument and output names. Each operation returns references. Use `wb$data(ref)` to read a result in R. Core evaluates omitted defaults and validates the operation. Input suggestions match declared types only. They cannot establish that a method is scientifically appropriate.

## Read a result

Pass references directly to operations. Use these methods when you want to inspect or export a value, including before retention.

```r
wb$describe(saved$pca)
wb$preview(saved$pca, n = 3L)
coords <- wb$data(saved$pca)
wb$export(saved$pca, "coordinates.tsv.gz")
```

For example, after a PeakVI fit, `wb$data(fit$fit_summary)` is a data frame ready for R. For a Leiden result, `wb$data(cl$clusters)` gives a vector named by cell ID. Spaces have cells in rows. A 2D space gives a table with cell_id, x and y. Other spaces give a matrix with cell IDs as row names. Registered single-fragment count matrices stay disk-backed. Models remain references. Use `?result_data` for preview limits and export options. Choose a new filename outside the bundle and session directories. Exporting does not retain a result in the bundle.

## Find a next step and inspect the map

Continue with the open client from the preceding example. Use the same functions on reopened references. Install ggplot2 for plotting and BPCells for matrix-backed overlays.

```r
wb$suggest(saved$pca)
wb$suggest(saved$pca, query = "cluster cells")
wb$guide("leiden", from = saved$pca)
wb$inputs("leiden")
```

Suggestions match the active catalog and the available types, without sending data to an external service. The table shows matching arguments, missing input kinds, required parameters and outputs. A type match is a starting point. Check model family, table schema, cell coverage and the method's scientific assumptions. The guide prints a call template. Replace every `choose_*` placeholder with your choice. A guide never executes the method.

```r
clusters <- rep_ops$leiden(space = saved$pca, k = 20L, seed = 4L)
p <- wb$plot(saved$map, color_by = clusters$clusters, labels = TRUE)
ggplot2::ggsave("clusters.pdf", p, width = 7, height = 5)
```

For a matrix with the following marker names, use an explicitly retained normalized matrix or an imported matrix ID available in your bundle. You can also use `norm$matrix` while that output is staged.

```r
genes <- c("Cd19", "Pax5", "Kit", "Flt3")
wb$plot(saved$map, matrix = "rna", features = genes)
wb$dotplot("rna", genes, group_by = clusters$clusters)
```

The feature panels use a shared color scale. Dot area shows the percentage of measured cells above zero. Color shows the mean on the stored scale, including measured zeros. No normalization is applied at plot time. Missing values are excluded from those calculations. Inspect `p$data` for the plotted data. These are editable ggplot objects. Save or register figures explicitly if they belong in the permanent record.

For within-population kNN in scwbRepresentation 0.1.2, setting `include_query = FALSE` excludes the entire query group from the candidate pool. For self-exclusion only, specify both cell populations explicitly, include the query group, request one extra neighbor, remove self matches by cell ID and truncate to the requested count. Check that the selected cells have coordinates.

Keep the clustering behind the figure if you intend to use it later.
Closing an unfinished session leaves its checkpoint in the workspace.
For a handoff, record the map and cluster keys and the reason for choosing them.

```r
labels <- wb$keep(groups = clusters$clusters)
print(c(map = map_key, groups = labels$groups$key))
wb$close()
```

## Monitor a background job

Use `scwb_status("example.bundle")` from another process while the worker is
running. It reads session metadata without opening the database. If you
provided a custom workspace root, supply it here too. Once you identify the
expected session and operation, call
`scwb_wait("example.bundle", session_id = id, timeout = 600)` with its ID.
A timeout or an unknown writer on another machine is inconclusive. Before
retrying a computation, check the worker exit and retained results. For an
open client use `wb$status()` and `wb$wait(session_id = id)`. These calls
require core with live session monitoring support.

## Continue in another R process

```r
library(scwbClient)
wb <- scwb_open("example.bundle", read_only = TRUE)
maps <- subset(wb$results(), output == "space_2d" & state == "retained")
print(maps)
# This example assumes the bundle contains one retained 2D map.
stopifnot(nrow(maps) == 1L)
map <- wb$get(maps$key)
wb$history(map)
xy <- wb$data(map)
plot(xy$x, xy$y, asp = 1)
wb$close()
```

When several results match, choose by the full key and inspect their histories. Names passed to `keep()` label the returned R object only. For durable reuse keep the key from the returned reference, such as `saved$map$key`. References belong to one open client. For lower-level access, `wb$load(ref)` returns core primitives for staged results and retained artifacts. Some complex outputs may lack reusable bindings. Inspect their history instead of guessing identifiers.

## Checkpoints and retention

* Choose a persistent, writable workspace outside the bundle. By default the client uses a sibling directory ending in `.sessions`. The first calculation creates a durable session. A successful operation checkpoints it.
* Closing leaves checkpoints available. To continue, activate the same packs, inspect `wb$sessions()` and call `wb$resume(workspace)` with the selected path. Retrieve references using keys from `wb$staged()`. A fresh client does not choose an earlier workspace for you.
* If an execution fails, inspect the original error and the recorded session. The client pauses further execution. Call `wb$resume()` to revalidate the current checkpoint. If publication was interrupted, first inspect the bundle history and receipt. No failed mutation is automatically retried.
* Retaining results ends the active session. Inspect `wb$receipt()` for companions and skipped ancestors. A skipped upstream run can still appear in the provenance graph. The next calculation starts a new session. Select distinct output IDs when comparing branches. A reference to an unselected branch cannot silently switch to another fit.
* No automatic workspace deletion. Long-running projects should budget disk space for checkpoints. Use core lifecycle tools for intentional cleanup.

## Adding packs

`wb$refresh("YourPackPackage")` activates an installed pack and rebuilds the functions. Look under `wb$ops` using the pack's registered namespace. Core operations appear under `wb$ops$core`. Reacquire captured functions after refresh. Pack activation is shared across the R process. The client never unloads a pack. Use only trusted packages.

## Verification

Run `R CMD build .` and then `R CMD check --no-manual scwbClient_0.2.1.tar.gz`. The matrix and plotting tests use BPCells and ggplot2 when available. Additional scripts exercise the installed client with synthetic data.

| Script in tools/ | Coverage |
|---|---|
| onboarding.R | Runs both onboarding tutorials, the operator inspection example and this README in fresh R processes. Pass a core onboarding directory to test a source checkout. |
| integration.R | Normalization, PCA, UMAP, selective retention, kNN and reopening |
| handoff.R | Three independent R processes, failed execution, recovery and read-only handoff |
| branches.R | Alternative fits, invalid references, duplicate selectors and exact output names |
| catalog.R | The nine-pack benchmark image, registered signatures and discovery ranking |
| visualization.R | Synthetic PCA and UMAP, staged and retained plots, numeric checks and PDF export |
| peakvi.R | Local Python scvi-tools fit and projection, followed by PyBench readback using peakvi_read.py |
| extension.R | New SDK template pack installed in a temporary library and read back with core alone |

The first release targets the R interface. Core remains responsible for import, advanced lifecycle administration and scientific validation. No changes to the bundle format are required.

### Inspecting an operation before running it

Open a client with scwbStatistics activated to inspect the required matrix, group definitions
and the returned differential expression table. The pack's example adds both
groups to the call template even when the underlying interface permits NULL.

```r
wb <- scwbClient::scwb_open("example.bundle", packs = "scwbStatistics", read_only = TRUE)
wb$search("differential expression", test = "wilcoxon")
method <- wb$method("de_wilcox", format = "list")
if (!is.null(method)) print(method$compatibility)
g <- wb$guide("scwbstatistics::de_wilcox")
g$call
if (!is.null(g$example)) cat(readLines(g$example$path), sep = "\n")
wb$close()
```

The example is a standalone R script using a temporary bundle. Review it
before running in a separate R process. Neither help nor discovery executes
example code. Replace the template's choices with values from your experiment.
Older packs without an example index retain the schema-based template.


Use `wb$method("de_wilcox")` to print the method, assumptions, defaults and
limitations together. Capability filters require exact declared values.
An empty search means no active method declares every requested capability
and matches the query. A pack without method notes can still execute. Check
its documentation before interpreting a missing declaration.
