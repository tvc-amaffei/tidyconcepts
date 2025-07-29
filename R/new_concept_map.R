#' Create a New Concept Map Graph
#'
#' Initializes a new empty DiagrammeR graph object to hold a concept map.
#' This graph can later be populated with concept nodes, linking phrases, and
#' connections suitable for export to CXL (CmapTools XML format).
#'
#' @return A DiagrammeR graph object with no nodes or edges.
#' @export
#'
#' @examples
#' library(DiagrammeR)
#' g <- new_concept_map()
#' g
new_concept_map <- function() {
  # Create DiagrammeR graph
  DiagrammeR::create_graph(
    directed = TRUE,
    attr_theme = NULL
  )

}
