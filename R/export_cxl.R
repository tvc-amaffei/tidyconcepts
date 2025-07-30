#' Export a DiagrammeR graph into a CXL template file
#'
#' This version reads a template .cxl file and injects concept map data into it.
#'
#' @param graph A DiagrammeR graph object.
#' @param file Output path for the new .cxl file.
#' @param template Path to a valid .cxl template file (with empty concept/link lists).
#'
#' @return A string containing the resulting CXL XML.
#' @export
#'
#' @examples
#' # Create a simple concept map using helper functions
#' g <- new_concept_map()
#' g <- add_proposition(g, "Water", "Flows", "Downhill")
#' g <- add_proposition(g, "Downhill", "IsA", "Direction")
#'
#' # Export it to a valid CmapTools-compatible .cxl file
#' xml_string <- export_cxl(
#'   graph = g,
#'   file = "~/Downloads/test_cxl.cxl"
#' )
#'
#' # View or inspect the CXL content
#' cat(xml_string)
#'
#' @importFrom xml2 xml_find_first xml_ns xml_children write_xml xml_remove read_xml xml_add_child xml_set_attr
#' @importFrom dplyr filter pull
#' @importFrom DiagrammeR get_node_df get_edge_df
#' @importFrom purrr walk2
export_cxl <- function(graph, file, template = system.file("extdata/base_template.cxl", package = "tidyconcepts")) {

  doc <- xml2::read_xml(template)
  ns <- xml2::xml_ns(doc)

  # Rebind default namespace (if present) to prefix 'd1' if needed
  if (!"d1" %in% names(ns) && "" %in% names(ns)) {
    ns["d1"] <- ns[[""]]
  }

  # Locate map sections using the known prefix 'd1'
  concept_list <- xml2::xml_find_first(doc, ".//d1:concept-list", ns = ns)
  phrase_list  <- xml2::xml_find_first(doc, ".//d1:linking-phrase-list", ns = ns)
  conn_list    <- xml2::xml_find_first(doc, ".//d1:connection-list", ns = ns)

  if (any(sapply(list(concept_list, phrase_list, conn_list), is.null))) {
    stop("One or more required sections were not found in the template. Check for <concept-list>, <linking-phrase-list>, and <connection-list>.")
  }

  # Clear any existing entries
  xml2::xml_remove(xml2::xml_children(concept_list))
  xml2::xml_remove(xml2::xml_children(phrase_list))
  xml2::xml_remove(xml2::xml_children(conn_list))

  nodes <- DiagrammeR::get_node_df(graph)
  edges <- DiagrammeR::get_edge_df(graph)

  # Add <concept> nodes using qualified name (d1:concept)
  walk2(nodes$id, nodes$label, ~{
    xml2::xml_add_child(concept_list, "concept", id = as.character(.x), label = .y)
  })

  # Add <linking-phrase> and <connection> edges
  next_pid <- 1000
  for (i in seq_len(nrow(edges))) {
    from <- edges$from[i]
    to   <- edges$to[i]
    label <- edges$label[i]
    pid <- next_pid
    next_pid <- next_pid + 1

    xml2::xml_add_child(phrase_list, "linking-phrase", id = as.character(pid), label = label)
    xml2::xml_add_child(conn_list, "connection", `from-id` = as.character(from), `to-id` = as.character(pid))
    xml2::xml_add_child(conn_list, "connection", `from-id` = as.character(pid), `to-id` = as.character(to))
  }

  xml2::write_xml(doc, file, options = "format")
  as.character(doc)
}
