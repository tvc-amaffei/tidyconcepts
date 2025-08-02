#' Add a Linking Phrase Node to a Concept Map
#'
#' Adds a linking phrase node (typically rendered between concepts) with
#' no border or background. Includes a CXL-style ID and optional coordinates.
#'
#' @param graph A DiagrammeR graph object.
#' @param label The linking phrase (e.g., "flows into").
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
#' result <- add_linkphrase(g, label = "flows into", return_id = TRUE)
#' result$graph |> render_graph()
#'
#' @importFrom DiagrammeR add_node node_aes node_data
add_linkphrase <- function(graph, label, cxl_id = NULL, x = NULL, y = NULL, return_id = FALSE) {
  if (is.null(cxl_id)) cxl_id <- generate_cxl_id()

  graph <- add_node(
    graph = graph,
    label = label,
    type = "linkphrase",
    node_aes = node_aes(
      shape = "plaintext",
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
