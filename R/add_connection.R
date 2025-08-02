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
#' @importFrom DiagrammeR add_edge get_node_df get_edge_df
#' @importFrom DiagrammeR select_edges_by_edge_id set_edge_attrs_ws clear_selection
add_connection <- function(graph, from_cxl_id, to_cxl_id, edge_id = NULL, return_id = FALSE) {
  if (is.null(edge_id)) edge_id <- generate_cxl_id()

  nodes <- DiagrammeR::get_node_df(graph)
  from_row <- nodes[nodes$cxl_id == from_cxl_id, ]
  to_row   <- nodes[nodes$cxl_id == to_cxl_id, ]

  if (nrow(from_row) == 0 || nrow(to_row) == 0) {
    stop("One or both CXL IDs not found in the graph.")
  }

  # Add the edge
  graph <- DiagrammeR::add_edge(
    graph = graph,
    from = from_row$id,
    to   = to_row$id
  )

  # Get the new edge ID (last edge added)
  edge_df <- DiagrammeR::get_edge_df(graph)
  new_edge_id <- max(edge_df$id)

  # Set cxl_id on the newly added edge
  graph <- DiagrammeR::select_edges_by_edge_id(graph, edges = new_edge_id)
  graph <- DiagrammeR::set_edge_attrs_ws(graph, edge_attr = "cxl_id", value = edge_id)
  graph <- DiagrammeR::clear_selection(graph)

  if (return_id) {
    return(list(graph = graph, cxl_id = edge_id))
  } else {
    return(graph)
  }
}
