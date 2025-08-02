#' Import a CXL File as a DiagrammeR Graph
#'
#' Reads a CmapTools `.cxl` file and reconstructs the concept map as a DiagrammeR graph.
#' Linking phrases are imported as intermediate nodes (with plaintext style), and connected
#' with two directed edges. Optionally, visual styles (shape, fillcolor, x/y coords) are applied.
#'
#' @param path Path to the `.cxl` file to import.
#' @param apply_styles Whether to apply styling from appearance lists. Defaults to TRUE.
#'
#' @return A DiagrammeR graph representing the concept map.
#' @export
#'
#' @examples
#' \dontrun{
#' library(DiagrammeR)
#' g <- import_cxl("inst/extdata/water_flows_downhill.cxl", apply_styles = FALSE)
#' render_graph(g)
#' g <- import_cxl("~/Downloads/water_flows_downhill-3.cxl", apply_styles = FALSE)
#' render_graph(g)
#' }
#'
#' @importFrom xml2 read_xml xml_ns xml_find_all xml_attr
#' @importFrom DiagrammeR create_graph
#' @importFrom dplyr %>%
import_cxl <- function(path, apply_styles = TRUE) {
  doc <- xml2::read_xml(path)
  ns <- xml2::xml_ns(doc)

  g <- DiagrammeR::create_graph(directed = TRUE)

  # --- Extract Concepts ---
  concept_nodes <- xml2::xml_find_all(doc, ".//d1:concept", ns)
  for (node in concept_nodes) {
    label <- xml2::xml_attr(node, "label")
    cxl_id <- xml2::xml_attr(node, "id")
    g <- add_concept(g, label = label, cxl_id = cxl_id)
  }

  # --- Extract Linking Phrases ---
  phrase_nodes <- xml2::xml_find_all(doc, ".//d1:linking-phrase", ns)
  for (node in phrase_nodes) {
    label <- xml2::xml_attr(node, "label")
    cxl_id <- xml2::xml_attr(node, "id")
    g <- add_linkphrase(g, label = label, cxl_id = cxl_id)
  }

  # --- Extract Connections ---
  conn_nodes <- xml2::xml_find_all(doc, ".//d1:connection", ns)
  for (node in conn_nodes) {
    from_cxl_id <- xml2::xml_attr(node, "from-id")
    to_cxl_id <- xml2::xml_attr(node, "to-id")
    g <- add_connection(g, from_cxl_id = from_cxl_id, to_cxl_id = to_cxl_id)
  }

  # --- Optional Style Application ---
  if (apply_styles) {
    g <- apply_cxl_styles(g, doc)
  }

  return(g)
}
