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
alternatives <- list(vector_selection = list(role = "trajectory_membership",
                     additional_roles = list("clustering"), value_kind = "categorical"))
stopifnot(matches(alternatives, output),
          !matches(alternatives, within(output, vector_role <- NULL)),
          !matches(alternatives, within(output, value_kind <- "continuous")))
