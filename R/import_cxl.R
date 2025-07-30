#' Import a CmapTools .cxl file into a DiagrammeR graph
#'
#' Parses a CmapTools .cxl file and reconstructs the concept map as a DiagrammeR graph.
#' Concept nodes and linking-phrase nodes are added; linking-phrases are rendered
#' without boxes via `shape = "plaintext"`. Edges are constructed from each pair of
#' <connection> elements that wrap a linking phrase.
#'
#' @param file Path to a `.cxl` file exported from CmapTools.
#'
#' @return A DiagrammeR graph object.
#' @export
#'
#' @importFrom xml2 read_xml xml_find_all xml_attr xml_ns
#' @importFrom DiagrammeR create_graph add_node add_edge get_node_df node_aes
#' @examples
#' g <- import_cxl("inst/extdata/water_flows_downhill.cxl")
#' DiagrammeR::render_graph(g)
import_cxl <- function(file) {
  doc <- xml2::read_xml(file)
  ns <- xml2::xml_ns(doc)

  # Extract concept elements
  concept_nodes <- xml2::xml_find_all(doc, ".//d1:concept", ns = ns)
  concepts <- data.frame(
    cxl_id = xml2::xml_attr(concept_nodes, "id"),
    label = xml2::xml_attr(concept_nodes, "label"),
    stringsAsFactors = FALSE
  )

  # Extract linking phrases
  link_nodes <- xml2::xml_find_all(doc, ".//d1:linking-phrase", ns = ns)
  links <- data.frame(
    pid = xml2::xml_attr(link_nodes, "id"),
    label = xml2::xml_attr(link_nodes, "label"),
    stringsAsFactors = FALSE
  )

  # Extract connection edges
  conn_nodes <- xml2::xml_find_all(doc, ".//d1:connection", ns = ns)
  conns <- data.frame(
    from = xml2::xml_attr(conn_nodes, "from-id"),
    to   = xml2::xml_attr(conn_nodes, "to-id"),
    stringsAsFactors = FALSE
  )

  # Create the graph
  g <- DiagrammeR::create_graph()

  # Add concept nodes (default appearance)
  for (i in seq_len(nrow(concepts))) {
    g <- DiagrammeR::add_node(g, label = concepts$label[i])
  }

  # Capture concept node ID mappings
  concept_map <- data.frame(
    cxl_id = concepts$cxl_id,
    internal_id = DiagrammeR::get_node_df(g)$id,
    stringsAsFactors = FALSE
  )

  # Add linking phrase nodes (plaintext = no box)
  for (i in seq_len(nrow(links))) {
    g <- DiagrammeR::add_node(
      g,
      label = links$label[i],
      node_aes = DiagrammeR::node_aes(
        shape = "plaintext",
        style = "solid",
        fillcolor = "white"
      )
    )
  }

  # Capture linking phrase node ID mappings
  n_concept <- nrow(concepts)
  link_map <- data.frame(
    cxl_id = links$pid,
    internal_id = DiagrammeR::get_node_df(g)$id[(n_concept + 1):(n_concept + nrow(links))],
    stringsAsFactors = FALSE
  )

  # Reconstruct edges from connections: concept → linking phrase → concept
  for (i in seq_len(nrow(links))) {
    pid <- links$pid[i]

    from_row <- conns[conns$to == pid, ]
    to_row   <- conns[conns$from == pid, ]

    if (nrow(from_row) == 1 && nrow(to_row) == 1) {
      from_id <- concept_map$internal_id[concept_map$cxl_id == from_row$from]
      link_id <- link_map$internal_id[link_map$cxl_id == pid]
      to_id   <- concept_map$internal_id[concept_map$cxl_id == to_row$to]

      g <- DiagrammeR::add_edge(g, from = from_id, to = link_id)
      g <- DiagrammeR::add_edge(g, from = link_id, to = to_id)
    }
  }

  return(g)
}
