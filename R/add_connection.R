#' Add a Connection Between Two Nodes (CXL ID Based)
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
#' res1 <- add_concept(g, "A", return_id = TRUE)
#' g <- res1$graph
#' cx1 <- res1$cxl_id
#'
#' res2 <- add_concept(g, "B", return_id = TRUE)
#' g <- res2$graph
#' cx2 <- res2$cxl_id
#'
#' g <- add_connection(g, cx1, cx2)
#'
#' @importFrom DiagrammeR add_edge edge_data get_node_df
add_connection <- function(graph, from_cxl_id, to_cxl_id, edge_id = NULL, return_id = FALSE) {
  if (is.null(edge_id)) edge_id <- generate_cxl_id()

  nodes <- DiagrammeR::get_node_df(graph)
  from_row <- nodes[nodes$cxl_id == from_cxl_id, ]
  to_row   <- nodes[nodes$cxl_id == to_cxl_id, ]

  if (nrow(from_row) == 0 || nrow(to_row) == 0) {
    stop("One or both CXL IDs not found in the graph.")
  }

  graph <- add_edge(
    graph = graph,
    from = from_row$id,
    to   = to_row$id,
    edge_data = edge_data(cxl_id = edge_id)
  )

  if (return_id) {
    return(list(graph = graph, cxl_id = edge_id))
  } else {
    return(graph)
  }
}
