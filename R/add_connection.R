#' Add a Connection Between Two Nodes
#'
#' Adds an edge to a DiagrammeR graph using CXL-style node IDs.
#'
#' @param graph A DiagrammeR graph object.
#' @param from_cxl_id The CXL ID of the source node.
#' @param to_cxl_id The CXL ID of the target node.
#' @param edge_id Optional CXL-style ID for the edge.
#' @param return_id If TRUE, returns both the graph and the CXL ID of the new edge.
#'
#' @return Updated DiagrammeR graph, or a list with graph and cxl_id.
#' @export
#'
#' @examples
#' g <- create_conceptmap()
#' g <- add_concept(g, "A")
#' g <- add_concept(g, "B")
#' g <- add_connection(g, "cx1", "cx2")
#'
#' @importFrom DiagrammeR add_edge edge_data
add_connection <- function(graph, from_cxl_id, to_cxl_id, edge_id = NULL, return_id = FALSE) {
  if (is.null(edge_id)) edge_id <- generate_cxl_id()

  nodes <- DiagrammeR::get_node_df(graph)
  from_id <- nodes$id[nodes$cxl_id == from_cxl_id]
  to_id <- nodes$id[nodes$cxl_id == to_cxl_id]

  graph <- add_edge(
    graph = graph,
    from = from_id,
    to = to_id,
    edge_data = edge_data(
      cxl_id = edge_id,
      stringsAsFactors = FALSE
    )
  )

  if (return_id) {
    return(list(graph = graph, cxl_id = edge_id))
  } else {
    return(graph)
  }
}
