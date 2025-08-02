#' Get DiagrammeR ID by CXL ID
#'
#' Finds the DiagrammeR node or edge ID (`d_id`) associated with a given `cxl_id`.
#'
#' @param graph A DiagrammeR graph object.
#' @param cxl_id A CXL ID string to look up.
#'
#' @return A list with `d_id` and `type` ("node" or "edge"), or `NULL` if not found.
#' @export
get_d_id_by_cxl_id <- function(graph, cxl_id) {
  nodes <- DiagrammeR::get_node_df(graph)
  edges <- DiagrammeR::get_edge_df(graph)

  if (!is.null(nodes$cxl_id) && cxl_id %in% nodes$cxl_id) {
    d_id <- nodes$id[which(nodes$cxl_id == cxl_id)[1]]
    return(list(d_id = d_id, type = "node"))
  }

  if (!is.null(edges$cxl_id) && cxl_id %in% edges$cxl_id) {
    d_id <- edges$id[which(edges$cxl_id == cxl_id)[1]]
    return(list(d_id = d_id, type = "edge"))
  }

  return(NULL)
}
