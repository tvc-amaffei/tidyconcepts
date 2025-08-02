#' Apply Appearance Attributes from CXL XML to a DiagrammeR Graph
#'
#' Reads concept, linking phrase, and connection appearance lists and applies
#' coordinates, colors, shapes, and line styles.
#'
#' @param g A DiagrammeR graph object
#' @param doc Parsed XML document from the CXL file
#'
#' @return Updated DiagrammeR graph with style attributes
#' @keywords internal
#'
#' @importFrom xml2 xml_find_all xml_attr
#' @importFrom DiagrammeR set_node_attrs set_edge_attrs
apply_cxl_styles <- function(g, doc) {
  ns <- xml2::xml_ns(doc)

  # Helper to safely apply node attributes
  set_node_if_exists <- function(graph, attr, value, cxl_id) {
    d_id <- get_d_id_by_cxl_id(graph, cxl_id)
    if (!is.null(d_id)) {
      graph <- DiagrammeR::set_node_attrs(graph, node_attr = attr, values = value, nodes = d_id)
    }
    graph
  }

  # Helper to safely apply edge attributes
  set_edge_if_exists <- function(graph, attr, value, cxl_id) {
    d_id <- get_d_id_by_cxl_id(graph, cxl_id)
    if (!is.null(d_id)) {
      graph <- DiagrammeR::set_edge_attrs(graph, edge_attr = attr, values = value, edges = d_id)
    }
    graph
  }

  # --- Concepts ---
  concept_appear <- xml2::xml_find_all(doc, ".//d1:concept-appearance", ns)
  for (node in concept_appear) {
    id <- xml2::xml_attr(node, "concept-id")
    x <- as.numeric(xml2::xml_attr(node, "x"))
    y <- as.numeric(xml2::xml_attr(node, "y"))
    fill <- xml2::xml_attr(node, "background-color")

    if (!is.na(x)) g <- set_node_if_exists(g, "x", x, id)
    if (!is.na(y)) g <- set_node_if_exists(g, "y", y, id)
    if (!is.na(fill)) g <- set_node_if_exists(g, "fillcolor", fill, id)
  }

  # --- Linking Phrases ---
  link_appear <- xml2::xml_find_all(doc, ".//d1:linking-phrase-appearance", ns)
  for (node in link_appear) {
    id <- xml2::xml_attr(node, "linking-phrase-id")
    x <- as.numeric(xml2::xml_attr(node, "x"))
    y <- as.numeric(xml2::xml_attr(node, "y"))
    fill <- xml2::xml_attr(node, "background-color")

    g <- set_node_if_exists(g, "shape", "plaintext", id)
    if (!is.na(x)) g <- set_node_if_exists(g, "x", x, id)
    if (!is.na(y)) g <- set_node_if_exists(g, "y", y, id)
    if (!is.na(fill)) g <- set_node_if_exists(g, "fillcolor", fill, id)
  }

  # --- Connections (edges) ---
  edge_appear <- xml2::xml_find_all(doc, ".//d1:connection-appearance", ns)
  for (node in edge_appear) {
    id <- xml2::xml_attr(node, "connection-id")
    line_color <- xml2::xml_attr(node, "line-color")
    line_width <- as.numeric(xml2::xml_attr(node, "width"))
    line_style <- xml2::xml_attr(node, "style")

    if (!is.na(line_color)) g <- set_edge_if_exists(g, "color", line_color, id)
    if (!is.na(line_width)) g <- set_edge_if_exists(g, "penwidth", line_width, id)
    if (!is.na(line_style)) {
      style <- switch(
        line_style,
        "1" = "solid",
        "2" = "dashed",
        "3" = "dotted",
        "solid" = "solid",
        "dashed" = "dashed",
        "dotted" = "dotted",
        "solid"  # default fallback
      )
      g <- set_edge_if_exists(g, "style", style, id)
    }
  }

  return(g)
}
