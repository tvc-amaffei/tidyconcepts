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
#' library(dplyr)
#'
#' g <- new_concept_map()
#' g <- add_proposition(g, "Water", "Flows", "Downhill")
#' g <- add_proposition(g, "Water", "Is", "Wet")
#' g <- add_proposition(g, "Downhill", "Isa", "Direction")
#' render_graph(g)
#'
#' @export
#' @importFrom dplyr filter pull
#' @importFrom DiagrammeR add_node add_edge get_node_df edge_aes
#'
add_proposition <- function(graph, from_node, linking_phrase, to_node) {
  nodes <- get_node_df(graph)

  # Add from_node if missing
  if (!(from_node %in% nodes$label)) {
    graph <- graph |> add_node(label = from_node)
    nodes <- get_node_df(graph)
  }

  # Add to_node if missing
  if (!(to_node %in% nodes$label)) {
    graph <- graph |> add_node(label = to_node)
    nodes <- get_node_df(graph)
  }

  # Get node IDs
  from_id <- nodes |> filter(label == from_node) |> pull(id)
  to_id   <- nodes |> filter(label == to_node) |> pull(id)

  # Add edge with label
  graph <- graph |>
    add_edge(
      from = from_id,
      to = to_id,
      edge_aes = edge_aes(label = linking_phrase)
    )

  return(graph)
}
