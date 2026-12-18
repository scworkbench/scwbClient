library(scwbClient)
# The installed core need not have packs. Test presentation with a complete
# fixture and check that all fields survive selective retrieval.
record <- list(reference = "Toy implementation", scope = "fixture",
               check = "arithmetic", result = "pass", tolerance = "1e-10")
spec <- list(op_name = "fixture::old", params = list(), method = list(
  capabilities = list(lifecycle = "deprecated", replacement = "fixture::new"),
  validation = list(record)))
method <- getFromNamespace(".method", "scwbClient")
validation <- getFromNamespace(".validation", "scwbClient")
deprecated <- getFromNamespace(".deprecated_op", "scwbClient")
stopifnot(deprecated(spec), identical(validation(spec, "list"), list(record)),
          identical(method(spec, "list", "validation"), list(record)),
          any(grepl("1e-10", capture.output(method(spec, "text")))),
          inherits(try(method(spec, "list", "invalid"), silent = TRUE), "try-error"))
