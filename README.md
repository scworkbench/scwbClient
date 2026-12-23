# scwbClient

Start with `scwbClient::scwb_help()` before opening a bundle. Use `scwbClient::scwb_help("import")` for a new data file, `scwbClient::scwb_help("continue")` for saved results or `scwbClient::scwb_help("sessions")` for unfinished work. These guides ship with current core.

Use `scwbClient::scwb_help("primitives")` to connect operations across sessions. A primitive is a typed scientific object. Pass its reference such as `fit$space` to the next method, ask it for cell IDs with `fit$space$cells()`, inspect values with `fit$space$preview()` and reopen retained results with `wb$get(key)`.

Call `scwbClient::scwb_methods()` for the complete reference method catalogue, even before opening a bundle. Use `wb$methods("graph")` for one kind and `ref$methods()` for a particular result. For a retained graph, `ref$nodes()` includes isolated nodes. Inspect `ref$bindings()` before interpreting node IDs as cells.

An R client for working with an existing scworkbench bundle. Activated packs supply callable functions. The client maintains a durable session, and core records the operations and dependencies.

## How was a result produced?

```r
result <- wb$get(key)
path <- result$ancestry()
print(path)
path$steps[, c("step", "operation", "package_version", "run_id")]
path$steps$params[[1]]
path$sources
```

This works on a retained result, including a matrix or space, without activating
its producing packs. Each step has its recorded inputs, outputs, parameters,
declared defaults and selectors. Long lists are abbreviated only when printing.
Use `path$details[[i]]` for the full record, `path$chronology` for timestamps
and `path$nodes` and `path$edges` for the computational subgraph.
`result$history()` returns the immediate producer. Inspect human judgments
separately with `wb$decisions()`. Ancestry stops at recorded inputs and
does not run operations or guarantee replay.

## What depends on a result?

```r
impact <- result$descendants()
print(impact)
impact$steps[, c("step", "operation", "run_id")]
impact$steps$outputs
unique(impact$capsules$capsule_id)
```

Start from the exact retained output you plan to change. For example, a fitted
model and its pseudotime values can have different downstream users. Check both
if replacing the fit. Each downstream operation appears once, including at a
join. Other inputs to the join appear in its input list. The report follows
recorded dependencies only. A shared snapshot alone does not establish one.

Capsule links identify evidence to review. Reading this report leaves all
results and decisions unchanged. A result with no downstream runs still has
a zero-row steps table and may have linked capsules.

## Reusing work across scripts

Opening a bundle reports cells, artifacts, recorded runs (including ingestion) and current decisions. When retained artifacts are present, use `wb$results()` to browse keys and `wb$history()` to inspect the computations. After `wb$keep()`, the client prints a retrieval call for the first selected output. Copy the call into a later script after reopening the same bundle.

On error, the client reports net changes since opening when any count changed. It compares retained artifacts, recorded runs and all decision capsules, including superseded versions. A revision therefore adds one capsule even when the current decision count stays the same. Staged outputs are separate. Reopening starts a new baseline.

The error hint includes retrieval calls for up to three recent selected outputs from this client. The total includes saved companions. The client makes no assumption about which operator produced results found at opening.

Use `scwb_open(path, quiet = TRUE)` or set `options(scwbClient.quiet = TRUE)` to silence all three reminders. Progress, retention warnings and decision review notices have their own controls.

### Recovery hints for R scripts

Recovery hints are on by default. Open the bundle at the top level of the script or console.

```r
wb <- scwbClient::scwb_open(path)
wb$recovery(FALSE)  # silence this client
wb$recovery()       # turn hints back on
```

You can also pass `recovery = FALSE` when opening a bundle or set `options(scwbClient.recovery = FALSE)` before opening clients.

An uncaught R error, including one in downstream plotting or table code, can print a reminder on standard error before R reports the original error. Check `wb$results()` and retrieve the relevant retained output with `wb$get(key)` before repeating a calculation. For staged work, inspect `wb$sessions()` after reopening and resume the matching workspace. Check inputs and parameters before reuse.

R restricts installation of global handlers. If the first open occurs inside a function or local handler, call `wb$recovery()` at the top level to install the listener. Closing the client silences its hints. The shared listener stays dormant when no clients participate. It never saves, resumes or reruns anything. Caught errors and process crashes may produce no hint.

## Install

Use R 4.1 or later with the matching core checkout. This client needs wb_space_axis and manifest-only operation pack validation, which older builds of 0.1.14 lack. Install the operation packs you want to use separately. From a source checkout run the following command in an environment containing that version of core.

```sh
R CMD INSTALL .
```

The example requires scwbRNA, scwbRepresentation and scwbNetworks with the neighbor graph operations, an imported gene count matrix named `rna` and enough cells and features for five PCA dimensions. For a self-contained synthetic example run `Rscript tools/integration.R` after installation.

## Fit a map

```r
library(scwbClient)
wb <- scwb_open("example.bundle")
wb$search("leiden")
wb$guide("scwbnetworks::graph_communities", format = "compact")
wb$activate("scwbRNA", "scwbRepresentation", "scwbNetworks")
wb$summary()
wb$search("pca")
wb$help("pca_fit")
wb$inputs("pca_fit")

rna <- wb$ops$scwbrna
rep_ops <- wb$ops$scwbrepresentation
norm <- rna$matrix_log_normalize(matrix = "rna", output_matrix_id = "logrna")
fit <- wb$ops$pca_fit(matrix = norm, n_components = 5L, seed = 1L)
latent <- fit$space
latent$methods()
latent$dimensions()
latent$preview(n = 3L)
map <- rep_ops$umap_fit(space = fit, dims = 1:5,
                         n_neighbors = 10L, seed = 41L)
wb$staged()
saved <- wb$keep(pca = fit$space, map = map$space_2d, normalized = norm$matrix)
wb$receipt()
map_key <- saved$map$key
```

Use exact argument and output names. Each operation returns a collection of references. Inspect `latent$methods()` for the available methods. Use `latent$cells()` for the ordered IDs, `latent$data()` for coordinates and `latent$history()` for the record. To pass coordinates to another operation, supply `latent` itself. A reference belongs to its open client. Save keys for use in another process.

Review `wb$plan_keep(...)` first. Successful publication ends the staging
session, so select everything you need in one call.

- In 0.2.8, `saved <- wb$keep(latent)` returns a retained reference when
  `latent` is a single reference. Use `saved$key` directly, as with `latent$keep()`.
- For a complete operation result, `saved <- wb$keep(fit)` and
  `saved <- fit$keep()` preserve all output names, even with one output.
- To label a reference locally, use `saved <- wb$keep(cluster_markers = markers)`
  and read `saved$cluster_markers`. A separate `id` string is invalid.
  Named selections, multiple selections and explicit `.include` always return
  a collection. Give colliding outputs distinct labels and select each only once.

If a selection fails before publication, inspect `wb$staged()`, correct the
selection and retry without rerunning the operation. To recover after reopening
the same bundle, use `wb$resume(workspace)` with the path in the error or
`wb$sessions()`, then `wb$staged()` and `wb$get(key)`. If publication may
have started, check `wb$history()`, `wb$results()` and `wb$sessions()` first.
An active checkpoint alone cannot rule out a committed publication.

The functions on `wb` also accept references. For example, `wb$data(latent)` and `latent$data()` read the same values. Core evaluates omitted defaults and validates the operation. Reference discovery checks declared pack contracts. Other input suggestions match declared kinds. They cannot establish that a method is scientifically appropriate.

## Register a custom figure, table or report

Use retained inputs and a writable client with no active session.
Pass the full retained keys from `wb$keys(saved)` directly as the named
`inputs` argument to `wb$capsule()`. This also works after reopening the
bundle. The client resolves both space and artifact bindings. A space can
have an empty artifact ID in a receipt. The
example continues the map above in a fresh working directory. Render the
files before registration. For your own figure, inspect the available
operations and supply your own catalog review. See
`help("capsule", package = "scwbClient")` for the fields.

```r
wb$search("map")
stopifnot(!any(file.exists(c("render.R", "map.png", "map.tsv"))))
review <- list(
  catalog_identity = "scworkbench.operation_catalog",
  catalog_version = as.character(packageVersion("scworkbench")),
  reviewed_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
  decision = "retain_as_capsule"
)
writeLines(c(
  'xy <- wb$data(saved$map)',
  'stopifnot(nrow(xy) == length(saved$pca$cells()))',
  'png("map.png")',
  'plot(xy$x, xy$y, asp = 1, main = "Map of the retained projection")',
  'dev.off()',
  'write.table(xy, "map.tsv", sep = "\t", row.names = FALSE, quote = FALSE)'
), "render.R")
source("render.R")
cap <- wb$capsule(
  name = "Map and coordinates",
  inputs = list(map = saved$map, projection = saved$pca$key),
  script = "render.R",
  outputs = list(
    plot = list(path = "map.png", role = "figure", media_type = "image/png"),
    coordinates = list(path = "map.tsv", role = "table",
                       media_type = "text/tab-separated-values")
  ),
  purpose = "custom_visualization",
  rationale = "Pair the study-specific map with its coordinate table.",
  catalog_review = review
)
cap$inputs
stopifnot(identical(cap$inputs$input_name, c("map", "projection")))
```

You can also pass `inputs = saved` in the same client. To register later,
save the named vector from `wb$keys(saved)` and pass it as `inputs` after
reopening the same bundle. Registration copies existing files and binds
the declared results. It does not execute the script or verify which inputs
it used.

## Record why a result was chosen

Use `wb$decide()` to bind a report to evidence in the bundle. Recording
and revising require a writable client with no active session.

- For already retained evidence, pass the reference or its full key directly.
  After reopening, use the key or `wb$get(key)`. Skip `wb$keep()`.
- For staged evidence, publish the selected outputs together with
  `wb$keep(...)` and use the returned references as shown below.
- If an unrelated session is active, you can leave its checkpoint in place.
  Close the client and reopen the bundle for writing without resuming it.
  Use the retained keys in the new client.

When recording a colleague's decision, give their name in `decided_by`
and yours in `recorded_by`. Record only confirmed judgments.

```r
choice <- wb$decide(
  title = "Keep the PCA as the basis for clustering",
  rationale = "Use all five fitted dimensions. Reserve the map for display.",
  evidence = list(pca = saved$pca, display = saved$map),
  decided_by = "Tutorial analyst",
  uncertainty = "Sensitivity to the dimension count remains open.")
print(choice$capsule_id)
```

Repeat the same `wb$decide()` call to recover the current capsule after a
restart. The client checks the complete submission, including the ordered
evidence labels, keys and bindings. Comparing titles and rationale alone can
miss a change in evidence. A retry of a revision also works with the original
predecessor ID while that revision remains current.

### Read evidence in recorded order

Read the reason directly from `wb$decisions()$rationale`. For one decision,
`wb$decision(id)$fields` contains the recorded arguments, including
`evidence_keys`. The `wb$decision(id)$inputs` data frame has one row per binding,
in one-based `input_order`. The remaining columns are `input_name`,
`entity_kind`, `entity_id`, `content_sha256`, `content_identity_scheme` and
`observed_identity_json` (all character). Count bindings with `nrow()`.

```r
entry <- wb$decision(choice$capsule_id)
bindings <- entry$inputs
hashes <- setNames(bindings$content_sha256, bindings$input_name)
evidence <- unlist(entry$fields$evidence_keys[bindings$input_name], use.names = TRUE)
names(hashes)                       # "pca" "display"
wb$get(evidence[["pca"]])           # reopen by retained key
```

`entry$capsule_id` identifies this decision. `entry$supersedes` and
`entry$superseded_by` give adjacent decision IDs or `NA`. Read each
revision separately because its evidence labels and count can change.

### Review possible changes to decision evidence

Here we compare a second UMAP using the same PCA and a larger neighborhood.
Keep it under a distinct ID. A new result can prompt a review without
changing the existing decision.

```r
alternative <- rep_ops$umap_fit(space = saved$pca, dims = 1:5,
  n_neighbors = 15L, seed = 41L, space_id_out = "umap_k15")
updated_map <- wb$keep(display = alternative$space_2d, model = alternative$model)$display
pending <- wb$review_decisions()
print(pending)
item <- pending[pending$capsule_id == choice$capsule_id &
                pending$candidate == updated_map$key, , drop = FALSE]
if (nrow(item) == 1L) {
  print(wb$decision(item$capsule_id)$reports)
  print(wb$history(wb$get(item$original)))
  print(wb$history(wb$get(item$candidate)))
}
```

Check the decision and both inputs before choosing an action. In this example
the original map remains the display for clustering. Keep the second map as
a separate comparison. If no review row matches, inspect the saved decisions
directly. A missing flag does not establish that the evidence is unchanged.

```r
if (nrow(item) == 1L) {
  note <- wb$resolve_decision(item, action = "preserve",
    reason = "The 15-neighbor map is a sensitivity check on the original display.",
    decided_by = "Tutorial analyst")
}
print(wb$review_decisions())
```

For a full revision, take the current `capsule_id` from `wb$decisions()`
and call `wb$revise_decision(current_decision_id, title, rationale, evidence, decided_by)`.
Supply the complete evidence list and repeat any optional metadata you want
to keep. This is equivalent to `wb$decide(..., supersedes = current_decision_id)`.
Use `wb$decisions(include_history = TRUE)`
to inspect earlier judgments. Current decisions appear in `wb$handoff()`.
See `help("decisions", package = "scwbClient")` for the available actions.

- `"reaffirm"` carries the rationale forward with the new evidence.
- `"revise"` requires a new `rationale`. Both actions supersede the
  previous note and retain its other evidence, alternatives and uncertainty.
- `"preserve"` keeps the original decision current and records the two
  results as separate branches. Read the record with
  `wb$decision(item$capsule_id)$preserved_branches`.

Refresh the list after each action. Stale rows are rejected. The detector
looks for later commits with the same operation, output, primitive and
nonempty set of named input entities. Parameters may differ. Commit times
are compared to the second, so ties can prompt review. An empty list
does not establish that all judgments are up to date. Check changes of
method, changed upstream inputs and indirect evidence separately.
A missing review service returns `NULL` in the handoff and reports an error
when queried directly.

## Read a result

Pass references directly to operations. Use these methods when you want to inspect or export a value, including before retention.

```r
wb$describe(saved$pca)
wb$preview(saved$pca, n = 3L)
coords <- wb$data(saved$pca)
wb$export(saved$pca, "coordinates.tsv.gz")
```

For example, after a PeakVI fit, `wb$data(fit$fit_summary)` is a data frame ready for R. After converting community memberships to cell labels, `wb$data(clusters$clusters)` gives a vector named by cell ID. Spaces have cells in rows. A 2D space gives a table with cell_id, x and y. Other spaces give a matrix with cell IDs as row names. Registered single-fragment count matrices stay disk-backed. For a model, pass the reference directly to another operation. Calling `wb$data()` on a model gives an error with guidance. Use `?result_data` for preview limits and export options. Choose a new filename outside the bundle and session directories. Exporting does not retain a result in the bundle.

In a separate trajectory analysis, `wb$data()` returns one row per point. After a
`slingshot_project` call saved in `projection`, draw each curve separately.

```r
curves <- wb$data(projection$curves)
curves <- curves[order(curves$key, curves$point), ]
ggplot2::ggplot(curves, ggplot2::aes(x, y, group = key)) + ggplot2::geom_path()
```

Use `wb$get(key)` or `wb$reopen(keys)` to request references explicitly.
`wb$data()` returns data or explains why it cannot materialize the result.
For a retained ordinary graph it returns the same edge table as `wb$edges()`.

### Inspect return shapes

Use `scwb_schema()` without a bundle or `wb$schema("decision")$inputs$columns`
on a client. Build a weighted graph from the retained coordinates.

```r
nn <- wb$ops$knn_neighbors(space = saved$pca, k = 5L)
network <- wb$ops$graph_from_neighbors(neighbors = nn$neighbors, k = 5L,
                                       symmetrize = "union", weighting = "inverse_distance")
graphs <- wb$keep(network = network$result)
ref <- graphs$network
ref$key                            # retained key for wb$get()
params <- wb$history(ref)$run$params
params$k                           # 5L
params$weighting                   # "inverse_distance"
edges <- wb$edges(ref)             # edge_id, source, target, direction, weight, distance
nrow(edges)
```

`network` names the reference in the returned collection. Edge attributes
after `direction` depend on the graph. Use `ref$attributes()` for graph attributes
and `ref$nodes()` for all node IDs, including isolates.

For cell assignments returned by
`communities_to_cells`, `labels <- wb$data(clusters$clusters)` gives
character labels such as `"community.000001"` named by cell ID. Use
`table(labels)` on the original labels to count cells per community.

## Find a next step and inspect the map

Continue with the open client from the preceding example. Use the same functions on reopened references. Install ggplot2 for plotting and BPCells for matrix-backed overlays.

```r
saved$pca$next_ops()
saved$pca$next_ops("neighbor", limit = 5L)
wb$suggest(saved$pca)
wb$search("neighbor", from = saved$pca, produces = "obs_table")
wb$guide("knn_neighbors", from = saved$pca, format = "compact")
guide <- wb$guide("scwbrepresentation::knn_neighbors", from = saved$pca, format = "list")
print(guide$call_text)  # includes exact result selectors declared by the operation
print(guide$input_notes) # includes help for optional primitive inputs
print(names(guide$parameters))
print(names(guide$outputs))
wb$inputs("knn_neighbors")
```

Use `ls(wb)` to discover client bindings and `wb[["name"]]` to test for a binding silently.
Filter results with `subset(wb$results(), kind == "matrix")`. Inspect one reference
with `ref$methods()` and `ref$describe()` before reading its data. The latter shows
the expected R format and a usage example without loading the payload.

Use `ref$next_ops()` on any staged or retained result. For example, `fit$model$next_ops("curves")` can find a projection operation when fitting returned a model. Inspect `wb$guide(operation, from = fit$model, format = "compact")` before calling it.

The result includes installed packs. `wb$suggest(from = ref)` defaults to active packs. Both check the reference against active and installed pack input contracts, including model signatures and table schemas. Incompatible slots are removed. A compatible row has at least one confirmed input. Inspect `hits$reason` for each slot. Unknown rows lack sufficient evidence. Inactive packs are checked from their declarations without running package code. Activate a trusted pack before execution. Other required inputs are inventoried by kind only. Check cell coverage, scientific assumptions and parameter choices before execution.

The default guide prints a call template. The compact view separates required arguments from optional example choices and shows defaults, output selectors and declared method conventions. The list format returns quietly. When a short name is ambiguous, choose one of the qualified names in the error. Replace every `choose_*` placeholder with your choice. A guide never executes the method.

When the owning pack ships a walkthrough, `g$walkthrough` gives the installed Markdown path. Review the example before running it. The client never executes a guide. For a graph workflow, inspect the guide from the network pack.

```r
g <- wb$guide("graph_from_neighbors", format = "list")
if (length(g$walkthrough)) cat(readLines(g$walkthrough), sep = "\n")
wb$plot(saved$map)
```


Core checks each candidate before execution. Exactly one must qualify and all
others must be ruled out. A display map cannot stand in for the latent space.
If evidence is incomplete or ambiguous, inspect the candidate reasons and
choose a suitable reference explicitly, for example `space = fit$space`.
Runtime checks of values, cell alignment and model linkage still apply.
Provenance records the same selected reference either way. See
`tools/collection_latent.R` for an example that reopens the bundle.

Graph communities are a table keyed by node ID. To use them as cell labels,
choose the space whose selected cells match the nodes exactly. With the
Networks and Statistics packs active, use the same vector for both calls.

```r
wb$activate("scwbStatistics")
groups <- wb$ops$graph_communities(source = ref, weight_attribute = "weight",
                                    resolution = 1, iterations = 2L, seed = 4L)
labels <- wb$ops$communities_to_cells(memberships = groups$memberships,
                                      space = saved$pca)$clusters
wb$plot(saved$map, color_by = labels, labels = TRUE)
markers <- wb$ops$markers_wilcox_seurat(matrix = saved$normalized, clusters = labels)
review_results <- wb$keep(labels = labels, markers = markers$markers,
                          memberships = groups$memberships)
```

If you supply the membership table or the graph community result directly,
the client can suggest a unique conversion from active or installed pack
contracts. It shows the activation command for an inactive pack. You choose
the matching space and run the conversion explicitly. See
`tools/collection_chain.R` for a complete example.

When reopening retained memberships for `slingshot_fit`, use
`memberships$next_ops("communities")` to check installed converters.
Activate `scwbNetworks` and convert against the full space used for the graph.
Pass the resulting `$clusters` reference to `slingshot_fit(clusters = ...)`.
If fitting a reviewed subset, supply `cell_ids` at fit time. The converter
preserves the original community labels and requires exact node coverage.

For a matrix with the following marker names, use an explicitly retained normalized matrix or an imported matrix ID available in your bundle. You can also use `norm$matrix` while that output is staged.

```r
genes <- c("Cd19", "Pax5", "Kit", "Flt3")
wb$plot(saved$map, matrix = "rna", features = genes)
```

Inspect the plotted data and keep the result keys with the figure. For a grouped dot plot use `wb$dotplot(matrix_id, genes, group_by = labels)` with a cell vector aligned to the matrix. See `tools/graph_handoff.R` for the graph export test.

```r
saveRDS(c(map = map_key), "map-keys.rds")
wb$close()
```

Before closing, run `wb$handoff()` to review results and decisions. On a
fresh client run `wb$handoff(readRDS("map-keys.rds"))` to check the required
keys. Unresolved outputs are history entries. Staged outputs belong to a live
workspace. For importing sample labels see `scwb_help("metadata")`.

## Verify the saved bundle

After closing writers, run a single content check on a quiet bundle.

```r
reader <- scwb_open("example.bundle", read_only = TRUE)
report <- reader$verify(required = readRDS("map-keys.rds"))
reader$close()
print(report)
stopifnot(report$ok)
```

This checks registered payloads, dependencies, capsule files and evidence
bindings. It also checks that the requested keys resolve. Review
`report$diagnostics`, `report$core$content_coverage` and
`report$unresolved` for warnings and limits. A nonempty SQLite write-ahead
log blocks validation. Close writers normally and retry. Never delete
journal files. See `help("verification", package = "scwbClient")`.
Scientific interpretation and numbers in unregistered reports still require
independent review.

## Prepare a copy for a recipient

A successful local read can still leave SQLite journal files. Close all
clients and writers. On the quiet copy to be transferred, run the following
after the checks above. Finalization needs write access.

```r
path <- "example.bundle"
b <- scworkbench::wb_open_bundle(path)
tryCatch(scworkbench::wb_finalize_recipient_bundle(b),
         finally = scworkbench::wb_close_bundle(b))
stopifnot(isTRUE(scworkbench::wb_recipient_readiness(path)$ready))

reader <- scwb_open(path, read_only = TRUE, immutable = TRUE)
check <- tryCatch(reader$handoff(readRDS("map-keys.rds")),
                  finally = reader$close())
stopifnot(all(check$required$status == "available"))
```

Use immutable mode only on an unchanging copy. If work resumes, finalize
again before the next transfer.

## Monitor a background job

During long methods and publication the client starts an independent R
observer. It reports elapsed time to standard error every 30 seconds. Use
`scwb_open(path, interval = 10)` for shorter intervals or `progress = FALSE`
for a quiet client. The observer reads session metadata and never connects to
SQLite. For ordered matrix reads the observer samples the latest input and
axis, for example `reader matrix delivered 4096/26723 cells`. The count covers
slices handed to the operation, including lazy views. Calculation and writing
may continue after the last slice. Each input has its own total. Indexed reads
and repeated passes have no ordered counter. Packs can report their own
phases, such as VST fitting or the two passes of TF-IDF. On each heartbeat
the observer shares the latest measured units and their timestamp through
`scwb_status(path)$last_measurement`. A missing value means no measurement
is available for this running operation. These temporary samples stay
outside the bundle and disappear when the observer stops normally.

Graph operations report the latest measured rows or bytes and
the time that counter changed. Retention also counts runs processed before
final commit. Repeated timestamps mean no new measurement
is available. A live worker can stay in one phase across many training epochs.

Use `scwb_status("example.bundle")` from another process while the worker is
running. Inspect `phase`, `elapsed_seconds` and `last_activity` for the latest observed transition. Long calculations can stay in one phase. The monitor reads session metadata without opening the database. If you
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
refs <- wb$reopen(readRDS("map-keys.rds"))
map <- refs$map
stopifnot(map$key %in% maps$key)
wb$history(map)
print(wb$decisions())
for (id in wb$decisions(for_result = map)$capsule_id) {
  entry <- wb$decision(id)
  print(entry$reports)
  print(entry$inputs)
}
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

Discovery shows the R package (`scwbNetworks`) alongside its operation namespace (`scwbnetworks`). After checking that you trust the package, activate it with `wb$activate("scwbNetworks")` or `wb$activate("scwbnetworks")`. The client accepts exact namespaces and resolves unique package names regardless of case. A typo produces a suggestion without loading the suggested package.

You can search for an upstream function or library, such as
`wb$search("FindVariableFeatures")` or `wb$search("ruptures")`. Search
includes the algorithm, references and capabilities declared by each pack.
Check the returned guide for the supported inputs and method settings.

Search returns every matching operation as a data frame. The default preview shows the total and the first eight matches in search order. Names rank ahead of incidental text matches. Use `hits <- wb$search("de")` and `print(hits, full = TRUE)` to see every row and activation command. Use `as.data.frame(hits)` for ordinary data frame printing.

Use `wb$search("leiden")` to discover installed methods and `wb$guide()` to inspect one before activating it. Limit search to callable operations with `scope = "active"`. Use `wb$activate("YourPackPackage")` to load a trusted pack and rebuild the functions. For a unique active name, `wb$ops$pca_fit` and `wb$ops$scwbrepresentation$pca_fit` are the same function. When two active packs share a name, choose the qualified function. Look under `wb$ops` using the pack's registered namespace. Core operations appear under `wb$ops$core`. Reacquire captured functions after refresh. Pack activation is shared across the R process. The client never unloads a pack. Use only trusted packages.

## Verification

Run `R CMD build .` and then `R CMD check --no-manual scwbClient_0.2.4.tar.gz`. The matrix and plotting tests use BPCells and ggplot2 when available. Additional scripts exercise the installed client with synthetic data.

| Script in tools/ | Coverage |
|---|---|
| onboarding.R | Runs both onboarding tutorials, the operator inspection example and this README in fresh R processes. Pass a core onboarding directory to test a source checkout. |
| decisions.R | Retention, decision registration, correction, verified report and read-only review |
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
wb$search(test = "wilcoxon", fold_change = "seurat_lognormalize",
          adjustment_scope = "all_features", explain = TRUE)
wb$method("de_wilcox", section = "definition")
wb$validation("de_wilcox")
wb$example("de_wilcox")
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

## Inspect a handoff

For a quiet bundle open a read-only client and inspect `wb$overview()` for
the cell count, matrices, spaces, reference keys, decisions and session states.
Start with `wb$decisions()` and read relevant reports before revising a branch.
Use `scwbClient::scwb_help("decisions")` for the worked example. The staged
table covers only the checkpoint attached to this client. Other unfinished
work appears in the session inventory. An unresolved binding warrants a
history check. Confirm actual training settings using a retained fit summary.

For a possibly active writer, call `scwb_status(path)` before opening the bundle.

Use `scwb_open(path, read_only = TRUE)` for a short working read on Linux.
You can read committed results while another process checks the source,
takes a session snapshot or computes privately. SQLite can consult its WAL.
All clients must use the same updated core on local storage.
Publication requires exclusive access and can time out or fail immediately.
Close with `wb$close()` as soon as you fetch the data. A dashboard should fetch and close for
each refresh, then draw from the returned values. Retry after an exclusive
writer finishes. Never remove WAL or SHM files.

For a finalized, unchanging recipient copy, including a read-only mount,
use `scwb_open(path, read_only = TRUE, immutable = TRUE)`. Core defaults
to this strict recipient mode in `wb_open_bundle(path, read_only = TRUE)`.
Use `immutable = FALSE` there to request a working read.

Use `wb$example("peakvi_fit")` after activating scwbLatent to see the client
call and installed teaching script. A qualified operation identifier such as
`scwblatent::peakvi_fit` names a catalog entry. Invoke it with
`wb$ops$scwblatent$peakvi_fit(...)` after supplying the required arguments.

For a missing match, `explain = TRUE` lists which requested capabilities
are undeclared and which values differ. The exact column refers to declared
capabilities only. Verify each method's scientific assumptions independently.
`wb$validation()` shows pack-reported evidence without rerunning the tests.
Missing evidence leaves compatibility unknown.

## Import a trusted Seurat object

Use a matching core build with the external intake SDK, SeuratObject 5
and a Seurat object with one counts layer per assay. Start with a new bundle.

```r
scworkbench::wb_close_bundle(scworkbench::wb_init_bundle("incoming.bundle"))
wb <- scwbClient::scwb_open("incoming.bundle")
report <- wb$import_seurat("analysis.rds")
print(report)
saveRDS(report$source_ref, "source-ref.rds")
wb$close()
```

This imports counts, reductions and cell metadata even when no adapter is
active. For another import, activate trusted adapter packages before calling
`import_seurat` to allow a unique compatible fit to be adopted automatically.
Use `auto = FALSE` to review first. Only packages explicitly activated on
this client contribute adapters. Inspect them with `wb$import_adapters()`.

To add a fit later, open the same bundle with the chosen adapter package.
The following example assumes `package_name` names a trusted installed
adapter for that source. Review each candidate's path and target. Assign
the complete selected record to `choice` before running the final call.

```r
wb <- scwbClient::scwb_open("incoming.bundle", packs = package_name)
source <- readRDS("source-ref.rds")
choices <- wb$plan_adoption(source)
str(choices)
# After review, use the selection from the chosen record.
result <- wb$adopt(source, choice$selection)
wb$close()
```

Retry adoption with the same selection and source. An existing receipt
contributes zero new fits. For in-memory imports pass the original object
as `capture` to planning, adoption and replay. See `?scwb_open` for the
generic import callback and receipt methods.
