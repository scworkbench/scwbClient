# The weak reference points to the exact open client, never a path that
# could be rebound to a different handle. It is empty after serialization.
.ref_client <- function(x) {
  link <- attr(x, "client", exact = TRUE)
  ctx <- if (!is.null(link)) rlang::wref_key(link)
  if (is.null(ctx) || !identical(x$owner, ctx$owner))
    .abort("The original client is unavailable. Reopen retained results with wb$get(key) or wb$reopen(saved_keys).")
  .open(ctx)
  ctx
}

.ref_capabilities <- function(ctx, ref) {
  if (ref$state == "unresolved") return(c("methods", "history"))
  current <- if (ref$state == "staged" && !identical(ref$scope, ctx$s$session_id))
    .resolve(ctx, ref) else ref
  graph <- current$kind == "graph"
  readable <- if (graph) current$state == "retained" else
    current$kind != "model_ref" && !is.null(.result_format(current$kind, NULL))
  c("methods", "describe", "history", "preview", "next_ops",
    if (current$state == "retained") c("certificate", "ancestry", "descendants"),
    if (readable) "data",
    if (graph && readable) "edges",
    if (!ctx$read_only && current$state == "staged") "keep",
    if (!graph || readable) names(.intrinsic_methods(ctx, current)))
}

# Bind only the reference and method name, even for an extracted method.
# Resolve ownership and lifecycle again when the method is actually called.
.ref_method <- function(ref, name) {
  force(ref)
  force(name)
  switch(name,
    methods = function() .ref_capabilities(.ref_client(ref), ref),
    next_ops = function(query = "", limit = Inf, scope = c("all", "active"))
      structure(.suggest(.ref_client(ref), ref, query, limit, match.arg(scope)),
                class = c("scwb_next_ops", "data.frame")),
    describe = function() .describe_result(.ref_client(ref), ref),
    certificate = function() {
      ctx <- .ref_client(ref)
      x <- .resolve(ctx, ref)
      scworkbench::wb_entity_certificate(ctx$b, x$storage, x$id)
    },
    history = function() .history(.ref_client(ref), ref),
    ancestry = function() .ancestry(.ref_client(ref), ref),
    descendants = function() .descendants(.ref_client(ref), ref),
    preview = function(n = 6L) .preview_result(.ref_client(ref), ref, n),
    data = function() .result_data(.ref_client(ref), ref),
    edges = function(max_edges = 1000000L) .edges(.ref_client(ref), ref, max_edges),
    keep = function(.prefix = NULL, .description = NULL, .include = character(), .warn = TRUE) {
      retained <- .keep(.ref_client(ref), list(ref), .prefix, .description, .include, .warn)
      unclass(retained)[[1L]]
    },
    function(...) {
      ctx <- .ref_client(ref)
      .intrinsic_methods(ctx, ref)[[name]](...)
    })
}

`$.scwb_ref` <- function(x, name) {
  if (exists(name, envir = x, inherits = FALSE)) return(x[[name]])
  available <- .ref_capabilities(.ref_client(x), x)
  if (!name %in% available)
    .abort("No $", name, " method for this ", x$kind, " reference. Available methods: ",
           paste(available, collapse = ", "), ".")
  .ref_method(x, name)
}
