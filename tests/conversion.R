library(scwbClient)
matches <- getFromNamespace(".vector_target", "scwbClient")
output <- list(primitive_kind = "cell_vector", value_kind = "categorical",
               vector_role = "clustering")
role <- function(x) list(vector_selection = list(role = x, value_kind = "categorical"))
values <- function(x) list(vector_contract = list(role = "any", value_kinds = list(x)))
stopifnot(matches(NULL, output),
          matches(role("clustering"), output),
          matches(values("categorical"), output),
          !matches(role("sample"), output),
          !matches(values("numeric"), output),
          !matches(list(kind = "cell_vector"), output),
          !matches(NULL, list(primitive_kind = "obs_table")))
