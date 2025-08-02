#' Create a new concept map graph with metadata
#'
#' This function creates a DiagrammeR graph that includes CmapTools-compatible metadata.
#' All CXL metadata fields are stored as prefixed global attributes (`cxl_`) in the graph,
#' allowing for round-trip compatibility and semantic preservation.
#'
#' @param title The title of the concept map. Default is "Untitled".
#' @param language The language code (e.g., "en"). Default is "en".
#' @param format The format string, defaulting to "text/xml".
#'
#' @return A DiagrammeR graph object with embedded CXL metadata attributes.
#' @export
#'
#' @examples
#' library(DiagrammeR)
#' g <- create_conceptmap(
#'   title = "Water Flows Downhill",
#'   language = "en",
#'   format = "text/xml"
#' )
#' g <- add_concept(g, label = "Water")
#' render_graph(g)
#'
#' @importFrom DiagrammeR create_graph add_global_graph_attrs
create_conceptmap <- function(title = "Untitled", language = "en", format = "text/xml") {
  g <- DiagrammeR::create_graph(directed = TRUE, attr_theme = NULL)

  # Embed CXL metadata as global graph attributes (prefixed)
  g <- DiagrammeR::add_global_graph_attrs(g, attr = "cxl_dc_title", value = title, attr_type = "graph")
  g <- DiagrammeR::add_global_graph_attrs(g, attr = "cxl_dc_language", value = language, attr_type = "graph")
  g <- DiagrammeR::add_global_graph_attrs(g, attr = "cxl_dc_format", value = format, attr_type = "graph")

  # Standard visual display attributes for rendering
  g <- DiagrammeR::add_global_graph_attrs(g, attr = "label", value = title, attr_type = "graph")
  g <- DiagrammeR::add_global_graph_attrs(g, attr = "labelloc", value = "t", attr_type = "graph")
  g <- DiagrammeR::add_global_graph_attrs(g, attr = "fontsize", value = "20", attr_type = "graph")

  g
}
