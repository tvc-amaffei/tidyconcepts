#' Create a New Concept Map Graph
#'
#' Initializes a new empty DiagrammeR graph object to hold a concept map.
#' Supports title and metadata fields that can be exported to CXL.
#'
#' @param title A character string for the concept map title.
#' @param creator Name of the creator (e.g., "Your Name").
#' @param contributor Name of another contributor (optional).
#' @param rightsHolder Name of copyright holder or organization.
#' @param language Language code (e.g., "en").
#' @param format Format string (default "text/xml").
#' @param publisher Publisher of the concept map (optional).
#' @param source Source reference (optional).
#'
#' @return A DiagrammeR graph object with metadata stored as graph attributes.
#' @export
#'
#' @examples
#' g <- new_concept_map(
#'   title = "Water Flows Downhill",
#'   creator = "A. Maffei",
#'   rightsHolder = "Relations Foundation"
#' )
#' DiagrammeR::render_graph(g)
new_concept_map <- function(
    title = "Untitled",
    creator = NULL,
    contributor = NULL,
    rightsHolder = NULL,
    language = "en",
    format = "text/xml",
    publisher = NULL,
    source = NULL
) {
  graph <- DiagrammeR::create_graph(
    directed = TRUE,
    attr_theme = NULL
  )

  # Helper to add only non-null attrs
  add_attr_if_not_null <- function(graph, attr, value) {
    if (!is.null(value)) {
      graph <- DiagrammeR::add_global_graph_attrs(
        graph,
        attr = attr,
        value = value,
        attr_type = "graph"
      )
    }
    graph
  }

  graph <- graph |>
    DiagrammeR::add_global_graph_attrs("label", title, "graph") |>
    DiagrammeR::add_global_graph_attrs("labelloc", "t", "graph") |>
    DiagrammeR::add_global_graph_attrs("fontsize", "20", "graph") |>
    add_attr_if_not_null("dc:title", title) |>
    add_attr_if_not_null("dc:creator", creator) |>
    add_attr_if_not_null("dc:contributor", contributor) |>
    add_attr_if_not_null("dct:rightsHolder", rightsHolder) |>
    add_attr_if_not_null("dc:language", language) |>
    add_attr_if_not_null("dc:format", format) |>
    add_attr_if_not_null("dc:publisher", publisher) |>
    add_attr_if_not_null("dc:source", source)

  return(graph)
}
