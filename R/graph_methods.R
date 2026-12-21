.graph_spec <- function(kind) {
  if (!identical(kind,"graph")) return(character())
  c(nodes="Retained node IDs in order, including isolates.",
    edges="Retained edge IDs, ordered endpoints, direction and attributes.",
    attributes="Typed graph, node and edge fields in entity order.",
    bindings="Axis declarations, ordered mappings and source verification.")
}

.graph_methods <- function(ctx,ref) {
  id <- function() {
    x <- .resolve(ctx,ref)
    if (x$kind!="graph" || x$state!="retained") .abort("Supply a retained graph.")
    x$id
  }
  graph <- function() scworkbench::wb_art_graph_columns(ctx$b,id())
  list(nodes=function() graph()$content$nodes,
    edges=function(max_edges=1000000L) scworkbench::wb_art_graph_edges(ctx$b,id(),max_edges),
    attributes=function() lapply(graph()$content$attributes,function(fields) {
      if (!length(fields)) return(data.frame())
      values <- stats::setNames(lapply(fields,`[[`,"values"),vapply(fields,`[[`,character(1),"name"))
      as.data.frame(values,check.names=FALSE,stringsAsFactors=FALSE)
    }),
    bindings=function() {
      bindings <- graph()$associations
      rows <- lapply(bindings,function(b) data.frame(binding_id=rep(b$binding_id,length(b$mapping)),
        mapping_ordinal=as.character(seq_along(b$mapping)-1L),
        node_id=vapply(b$mapping,`[[`,character(1),"node_id"),
        axis_id=vapply(b$mapping,`[[`,character(1),"axis_id")))
      empty <- data.frame(binding_id=character(),mapping_ordinal=character(),node_id=character(),axis_id=character())
      list(declarations=lapply(bindings,function(b){b$mapping <- NULL; b}),
        mappings=if(length(rows)) do.call(rbind,rows) else empty,
        source_authority=scworkbench::wb_art_graph_info(ctx$b,id())$source_authority)
    })
}
