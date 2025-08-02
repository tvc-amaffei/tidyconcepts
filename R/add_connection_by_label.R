#' Add a Connection Between Two Nodes by Label
#'
#' Looks up node CXL IDs by label and adds a connection between them.
#'
#' @param graph A DiagrammeR graph object.
#' @param from_label Label of the source node.
#' @param to_label Label of the target node.
#' @param edge_id Optional CXL-style ID for the edge.
#' @param return_id If TRUE, returns both the graph and the CXL ID of the new edge.
#'
#' @return Updated DiagrammeR graph, or a list with graph and cxl_id.
#' @export
#'
#' @examples
#' library(DiagrammeR)
#' g <- create_conceptmap()
#' g <- add_concept(g, "A")
#' g <- add_concept(g, "B")
#' g <- add_connection_by_label(g, "A", "B")
#' render_graph(g)
add_connection_by_label <- function(graph, from_label, to_label, edge_id = NULL, return_id = FALSE) {
  from_info <- get_cxl_id_by_label(graph, from_label)
  to_info   <- get_cxl_id_by_label(graph, to_label)

  if (is.null(from_info) || is.null(to_info)) {
    stop("One or both labels not found in the graph.")
  }

  add_connection(
    graph,
    from_cxl_id = from_info$cxl_id,
    to_cxl_id = to_info$cxl_id,
    edge_id = edge_id,
    return_id = return_id
  )
}
