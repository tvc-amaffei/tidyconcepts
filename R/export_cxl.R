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
#' \dontrun{
#' # Create a simple concept map using helper functions
#' g <- create_conceptmap()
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
#' }
#'
#' @importFrom xml2 xml_find_first xml_ns xml_children write_xml xml_remove
#' @importFrom xml2 xml_text<- read_xml xml_add_child xml_set_attr
#' @importFrom dplyr filter pull
#' @importFrom DiagrammeR get_node_df get_edge_df
#' @importFrom purrr walk2
#' @importFrom rlang %||%
#' @importFrom tidyconcepts get_cxl_id_by_d_id
export_cxl <- function(graph, file, template = system.file("extdata/base_template.cxl", package = "tidyconcepts")) {
  doc <- read_xml(template)
  ns <- xml_ns(doc)

  g_nodes <- get_node_df(graph)
  g_edges <- get_edge_df(graph)

  # Extract Dublin Core metadata
  dc_title    <- attr(graph, "dc_title")    %||% "Untitled"
  dc_language <- attr(graph, "dc_language") %||% "en"
  dc_format   <- attr(graph, "dc_format")   %||% "text/xml"

  # Update metadata section
  metadata_node <- xml_find_first(doc, ".//d1:metadata", ns)
  if (!is.null(metadata_node)) {
    update_or_create_child <- function(parent, ns_prefix, tag, value) {
      existing <- xml_find_first(parent, paste0(ns_prefix, ":", tag), ns)
      if (!is.na(existing)) {
        xml_text(existing) <- value
      } else {
        xml_add_child(parent, paste0(ns_prefix, ":", tag), value)
      }
    }
    update_or_create_child(metadata_node, "dc", "title", dc_title)
    update_or_create_child(metadata_node, "dc", "language", dc_language)
    update_or_create_child(metadata_node, "dc", "format", dc_format)
  }

  if (!"d1" %in% names(ns) && "" %in% names(ns)) {
    ns["d1"] <- ns[[""]]
  }

  concept_list <- xml_find_first(doc, ".//d1:concept-list", ns)
  phrase_list  <- xml_find_first(doc, ".//d1:linking-phrase-list", ns)
  conn_list    <- xml_find_first(doc, ".//d1:connection-list", ns)

  if (any(sapply(list(concept_list, phrase_list, conn_list), is.null))) {
    stop("Missing required sections in the CXL template.")
  }

  xml_remove(xml_children(concept_list))
  xml_remove(xml_children(phrase_list))
  xml_remove(xml_children(conn_list))

  for (i in seq_len(nrow(g_nodes))) {
    row <- g_nodes[i, ]
    cxl_id <- get_cxl_id_by_d_id(graph, row$id)$cxl_id
    type <- row$type
    label <- row$label

    if (type == "concept") {
      xml_add_child(concept_list, "concept", id = cxl_id, label = label)
    } else if (type == "linkphrase") {
      xml_add_child(phrase_list, "linking-phrase", id = cxl_id, label = label)
    }
  }

  for (i in seq_len(nrow(g_edges))) {
    row <- g_edges[i, ]
    from_cxl <- get_cxl_id_by_d_id(graph, row$from)$cxl_id
    to_cxl   <- get_cxl_id_by_d_id(graph, row$to)$cxl_id
    xml_add_child(conn_list, "connection", `from-id` = from_cxl, `to-id` = to_cxl)
  }

  write_xml(doc, file, options = "format")
  as.character(doc)
}
