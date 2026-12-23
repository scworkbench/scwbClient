library(scwbClient)
all_schemas <- scwb_schema()
stopifnot(identical(names(all_schemas), c("decision", "history", "ancestry", "descendants", "keep", "edges", "data")),
          identical(scwb_schema("decision"), all_schemas$decision),
          identical(scwb_schema("data")[["cell_vector"]], "named vector"),
          inherits(try(scwb_schema("dec"), silent = TRUE), "try-error"))
stopifnot(setequal(names(all_schemas$data), unique(scwb_methods()$kind)))
stopifnot(grepl("scwb_ref", scwb_schema("decision")$evidence, fixed = TRUE))
