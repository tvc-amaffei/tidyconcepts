#' Import a CmapTools .cxl file into a DiagrammeR graph
#'
#' Parses a CmapTools .cxl file and reconstructs the concept map as a DiagrammeR graph.
#' Only concept nodes are created; linking phrases are used as edge labels.
#'
#' @param file Path to a `.cxl` file exported from CmapTools.
#'
#' @return A DiagrammeR graph object.
#' @export
#'
#' @importFrom xml2 read_xml xml_find_all xml_attr xml_ns
#' @importFrom DiagrammeR create_graph add_node add_edge get_node_df edge_aes
#' @examples
#' g <- import_cxl("inst/extdata/water_flows_downhill.cxl")
#' DiagrammeR::render_graph(g)
import_cxl <- function(file) {
  # Read and parse the XML document
  doc <- xml2::read_xml(file)
  ns <- xml2::xml_ns(doc)

  # Extract all concept elements
  concept_nodes <- xml2::xml_find_all(doc, ".//d1:concept", ns = ns)
  concepts <- data.frame(
    cxl_id = xml2::xml_attr(concept_nodes, "id"),
    label = xml2::xml_attr(concept_nodes, "label"),
    stringsAsFactors = FALSE
  )

  # Build DiagrammeR graph and add concept nodes
  g <- DiagrammeR::create_graph()
  for (i in seq_len(nrow(concepts))) {
    g <- DiagrammeR::add_node(g, label = concepts$label[i])
  }

  # Map from CXL ID to internal DiagrammeR node ID
  node_map <- data.frame(
    cxl_id = concepts$cxl_id,
    internal_id = DiagrammeR::get_node_df(g)$id,
    stringsAsFactors = FALSE
  )

  # Extract linking phrases
  link_nodes <- xml2::xml_find_all(doc, ".//d1:linking-phrase", ns = ns)
  links <- data.frame(
    pid = xml2::xml_attr(link_nodes, "id"),
    label = xml2::xml_attr(link_nodes, "label"),
    stringsAsFactors = FALSE
  )

  # Extract connections (edges in CXL)
  conn_nodes <- xml2::xml_find_all(doc, ".//d1:connection", ns = ns)
  conns <- data.frame(
    from = xml2::xml_attr(conn_nodes, "from-id"),
    to = xml2::xml_attr(conn_nodes, "to-id"),
    stringsAsFactors = FALSE
  )

  # Reconstruct edges based on linking-phrase pairs
  for (i in seq_len(nrow(links))) {
    pid <- links$pid[i]
    label <- links$label[i]

    from_row <- conns[conns$to == pid, ]
    to_row   <- conns[conns$from == pid, ]

    if (nrow(from_row) == 1 && nrow(to_row) == 1) {
      from_id <- node_map$internal_id[node_map$cxl_id == from_row$from]
      to_id   <- node_map$internal_id[node_map$cxl_id == to_row$to]

      g <- DiagrammeR::add_edge(
        g,
        from = from_id,
        to = to_id,
        edge_aes = DiagrammeR::edge_aes(label = label)
      )
    }
  }

  return(g)
}
