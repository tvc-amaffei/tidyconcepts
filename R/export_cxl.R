#' Export a DiagrammeR graph to CXL format for CmapTools
#'
#' Converts a DiagrammeR graph to a CXL-format XML string and writes it to a file.
#'
#' @param graph A DiagrammeR graph object.
#' @param file Path to write the resulting `.cxl` file.
#'
#' @return A string containing the XML content of the `.cxl` file.
#' @export
#'
#' @examples
#' g <- new_concept_map()
#' g <- add_linking_phrase(g, "Water", "Downhill", "Flows")
#' xml_string <- export_cxl(g, "~/Downloads/water_flows_downhill.cxl")
#' cat(xml_string)
export_cxl <- function(graph, file) {
  library(xml2)
  library(dplyr)

  # Extract nodes and edges
  nodes <- get_node_df(graph)
  edges <- get_edge_df(graph)

  # Set up XML namespaces
  ns <- c(cmap = "http://cmap.ihmc.us/xml/cmap/")
  root <- xml_new_root("cmap", .namespace = ns["cmap"])

  concept_list       <- xml_add_child(root, "concept-list")
  phrase_list        <- xml_add_child(root, "linking-phrase-list")
  connection_list    <- xml_add_child(root, "connection-list")

  # Add <concept> nodes
  purrr::walk2(nodes$id, nodes$label, ~{
    xml_add_child(concept_list, "concept", id = as.character(.x), label = .y)
  })

  # Add <linking-phrase> and <connection>
  next_phrase_id <- 1000
  for (i in seq_len(nrow(edges))) {
    from_id <- edges$from[i]
    to_id   <- edges$to[i]
    label   <- edges$label[i]
    phrase_id <- next_phrase_id
    next_phrase_id <- next_phrase_id + 1

    xml_add_child(phrase_list, "linking-phrase", id = as.character(phrase_id), label = label)

    xml_add_child(connection_list, "connection", `from-id` = as.character(from_id), `to-id` = as.character(phrase_id))
    xml_add_child(connection_list, "connection", `from-id` = as.character(phrase_id), `to-id` = as.character(to_id))
  }

  # Write to file and return string
  xml_str <- as.character(xml2::as_xml_document(root))
  xml2::write_xml(xml2::as_xml_document(root), file = file, options = "format")

  return(xml_str)
}
