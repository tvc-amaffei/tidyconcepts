#' Get or Add a Node by Label
#'
#' Tries to find a node in the graph by label and type. If not found and `reuse`
#' is FALSE or the node doesn't exist, adds it and returns its `cxl_id`.
#'
#' @param graph A DiagrammeR graph.
#' @param label The label to search for.
#' @param type Node type: "concept" or "linkphrase".
#' @param reuse Logical; whether to reuse a matching node if found.
#'
#' @return A list with elements: `graph` (updated) and `cxl_id` (character).
#' @export
#'
#' @examples
#' g <- create_conceptmap()
#' result <- get_or_add_node_by_label(g, "Water", "concept", reuse = TRUE)
#' result$cxl_id
get_or_add_node_by_label <- function(graph, label, type = c("concept", "linkphrase"), reuse = TRUE) {
  type <- match.arg(type)

  if (reuse) {
    info <- tryCatch(get_cxl_id_by_label(graph, label), error = function(e) NULL)
    if (!is.null(info)) return(list(graph = graph, cxl_id = info$cxl_id))
  }

  if (type == "concept") {
    graph <- add_concept(graph, label = label)
  } else {
    graph <- add_linkphrase(graph, label = label)
  }

  info <- get_cxl_id_by_label(graph, label)
  list(graph = graph, cxl_id = info$cxl_id)
}
