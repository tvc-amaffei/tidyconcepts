#' Add a Proposition to a Concept Map
#'
#' Adds a proposition consisting of a source concept, a linking phrase, and a target concept.
#' Concepts and linking phrases will be added if they do not already exist. Each proposition
#' is represented as two connections: concept → linking phrase → concept.
#'
#' @param graph A DiagrammeR graph object.
#' @param from Label of the source concept.
#' @param linkphrase Label of the linking phrase.
#' @param to Label of the target concept.
#' @param reuse Logical; whether to reuse nodes with matching labels if they already exist.
#'
#' @return An updated DiagrammeR graph with the proposition added.
#' @export
#'
#' @examples
#' library(DiagrammeR)
#' g <- create_conceptmap()
#' g <- add_proposition(g, "Observer", "records", "Process")
#' render_graph(g)
#'
#' @importFrom DiagrammeR add_edge
#' @importFrom tibble tibble
add_proposition <- function(graph, from, linkphrase, to, reuse = TRUE) {
  res_from <- get_or_add_node_by_label(graph, label = from, type = "concept", reuse = reuse)
  graph    <- res_from$graph
  from_id  <- res_from$cxl_id

  res_to <- get_or_add_node_by_label(graph, label = to, type = "concept", reuse = reuse)
  graph  <- res_to$graph
  to_id  <- res_to$cxl_id

  res_link <- get_or_add_node_by_label(graph, label = linkphrase, type = "linkphrase", reuse = reuse)
  graph    <- res_link$graph
  link_id  <- res_link$cxl_id

  graph <- add_connection(graph, from_cxl_id = from_id, to_cxl_id = link_id)
  graph <- add_connection(graph, from_cxl_id = link_id, to_cxl_id = to_id)

  return(graph)
}
