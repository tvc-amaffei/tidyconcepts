#' Add or connect nodes with a labeled edge
#'
#' Adds two nodes (if they do not already exist) to a DiagrammeR graph and
#' connects them with a directed edge labeled with the given linking phrase.
#'
#' @param graph A DiagrammeR graph object created with `create_graph()`.
#' @param from_node A character string. The label of the node the edge starts from.
#' @param to_node A character string. The label of the node the edge points to.
#' @param linking_phrase A character string used as the label for the directed edge.
#'
#' @return A DiagrammeR graph object with the nodes and labeled edge added.
#'
#' @examples
#' library(DiagrammeR)
#'
#' # Create an empty graph
#' g <- new_concept_map()
#' g <- add_linking_phrase(g, "Water", "Downhill", "Flows")
#' g <- add_linking_phrase(g, "Water", "Wet", "Is")
#' g <- add_linking_phrase(g, "Downhill", "Direction", "Isa")
#' #'
#' # Render the graph
#' render_graph(g)
#'
#' @export
add_linking_phrase <- function(graph, from_node, to_node, linking_phrase) {
  nodes <- get_node_df(graph)

  # Add from_node if missing
  if (!(from_node %in% nodes$label)) {
    graph <- graph %>% add_node(label = from_node)
    nodes <- get_node_df(graph)
  }

  # Add to_node if missing
  if (!(to_node %in% nodes$label)) {
    graph <- graph %>% add_node(label = to_node)
    nodes <- get_node_df(graph)
  }

  # Get node IDs
  from_id <- nodes %>% filter(label == from_node) %>% pull(id)
  to_id   <- nodes %>% filter(label == to_node) %>% pull(id)

  # Add edge with label
  graph <- graph %>%
    add_edge(
      from = from_id,
      to = to_id,
      edge_aes = edge_aes(label = linking_phrase)
    )

  return(graph)
}
