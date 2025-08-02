#' Add a Concept Node to a Concept Map
#'
#' Adds a labeled concept node to a DiagrammeR graph with appropriate attributes
#' and a unique CXL-style ID.
#'
#' @param graph A DiagrammeR graph object.
#' @param label The display label for the concept.
#' @param cxl_id Optional custom CXL ID; one will be generated if not provided.
#' @param x Optional x-position.
#' @param y Optional y-position.
#' @param return_id If TRUE, returns both the graph and the CXL ID of the new node.
#'
#' @return Updated DiagrammeR graph, or a list with graph and cxl_id.
#' @export
#'
#' @examples
#' library(DiagrammeR)
#' g <- create_conceptmap()
#' result <- add_concept(g, label = "Water", return_id = TRUE)
#' result$graph |> render_graph()
#'
#' @importFrom DiagrammeR add_node node_aes node_data
add_concept <- function(graph, label, cxl_id = NULL, x = NULL, y = NULL, return_id = FALSE) {
  if (is.null(cxl_id)) cxl_id <- generate_cxl_id()

  graph <- add_node(
    graph = graph,
    label = label,
    type = "concept",
    node_aes = node_aes(
      shape = "rectangle",
      style = "filled",
      fillcolor = "white",
      x = x,
      y = y
    ),
    node_data = node_data(
      cxl_id = cxl_id,
      stringsAsFactors = FALSE
    )
  )

  if (return_id) {
    return(list(graph = graph, cxl_id = cxl_id))
  } else {
    return(graph)
  }
}
