#' Get the CXL ID of a Concept, Linking Phrase, or Connection by Label
#'
#' Searches the DiagrammeR graph for a node or edge with the given label and
#' returns its CXL ID and type (`concept`, `linkphrase`, or `connection`).
#'
#' @param graph A DiagrammeR graph object.
#' @param label The label to search for (exact match).
#'
#' @return A list with `cxl_id` and `type`. If not found, throws an error.
#' @export
#'
#' @examples
#' g <- create_conceptmap()
#' g <- add_concept(g, label = "Water", cxl_id = "c1")
#' get_cxl_id_by_label(g, "Water")
get_cxl_id_by_label <- function(graph, label) {
  nodes <- DiagrammeR::get_node_df(graph)

  if (!is.null(nodes) && "label" %in% names(nodes)) {
    match_row <- which(nodes$label == label)

    if (length(match_row) > 0) {
      type <- nodes$type[match_row[1]]
      if (type %in% c("concept", "linkphrase")) {
        return(list(cxl_id = nodes$cxl_id[match_row[1]], type = type))
      }
    }
  }

  edges <- DiagrammeR::get_edge_df(graph)

  if (!is.null(edges) && "label" %in% names(edges)) {
    match_row <- which(edges$label == label)

    if (length(match_row) > 0) {
      return(list(cxl_id = edges$cxl_id[match_row[1]], type = "connection"))
    }
  }

  stop(paste("No concept, linking phrase, or connection found with label:", label))
}
