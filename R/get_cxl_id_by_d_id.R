#' Get CXL ID by DiagrammeR ID
#'
#' Finds the CXL ID associated with a DiagrammeR node or edge ID.
#'
#' @param graph A DiagrammeR graph object.
#' @param d_id A DiagrammeR ID.
#'
#' @return A list with `cxl_id` and `type`, or `NULL` if not found.
#' @export
get_cxl_id_by_d_id <- function(graph, d_id) {
  nodes <- DiagrammeR::get_node_df(graph)
  edges <- DiagrammeR::get_edge_df(graph)

  if (d_id %in% nodes$id) {
    cxl_id <- nodes$cxl_id[which(nodes$id == d_id)[1]]
    return(list(cxl_id = cxl_id, type = "node"))
  }

  if (d_id %in% edges$id) {
    cxl_id <- edges$cxl_id[which(edges$id == d_id)[1]]
    return(list(cxl_id = cxl_id, type = "edge"))
  }

  return(NULL)
}
