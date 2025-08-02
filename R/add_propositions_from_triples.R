#' Add Propositions from Triples to a Concept Map Graph
#'
#' Takes a tibble of from–linking phrase–to triples and adds them to a
#' DiagrammeR concept map. If `reuse = TRUE`, the function will reuse existing
#' concepts or linking phrases with the same label.
#'
#' @param graph A DiagrammeR graph to.
#' @param triples A tibble with columns `from`, `linkphrase`, and `to`.
#' @param reuse Logical; whether to reuse nodes with matching labels.
#'
#' @return Updated DiagrammeR graph with new propositions added.
#' @export
#'
#' @examples
#' library(tibble)
#' library(DiagrammeR)
#' g <- create_conceptmap()
#' triples <- tibble::tibble(
#'   from = c("Observer", "Process"),
#'   linkphrase = c("records", "undergoes"),
#'   to = c("Process", "Transformation")
#' )
#' g <- add_propositions_from_triples(g, triples, reuse = TRUE)
#' render_graph(g)
add_propositions_from_triples <- function(graph, triples, reuse = TRUE) {
  stopifnot(all(c("from", "linkphrase", "to") %in% colnames(triples)))

  for (i in seq_len(nrow(triples))) {
    from_label <- triples$from[i]
    link_label <- triples$linkphrase[i]
    to_label <- triples$to[i]

    # from
    if (reuse) {
      from_info <- tryCatch(get_cxl_id_by_label(graph, from_label), error = function(e) NULL)
      if (!is.null(from_info)) {
        from_cxl_id <- from_info$cxl_id
      } else {
        graph <- add_concept(graph, label = from_label)
        from_cxl_id <- get_cxl_id_by_label(graph, from_label)$cxl_id
      }
    } else {
      graph <- add_concept(graph, label = from_label)
      from_cxl_id <- get_cxl_id_by_label(graph, from_label)$cxl_id
    }

    # to
    if (reuse) {
      to_info <- tryCatch(get_cxl_id_by_label(graph, to_label), error = function(e) NULL)
      if (!is.null(to_info)) {
        to_cxl_id <- to_info$cxl_id
      } else {
        graph <- add_concept(graph, label = to_label)
        to_cxl_id <- get_cxl_id_by_label(graph, to_label)$cxl_id
      }
    } else {
      graph <- add_concept(graph, label = to_label)
      to_cxl_id <- get_cxl_id_by_label(graph, to_label)$cxl_id
    }

    # Linking phrase
    if (reuse) {
      link_info <- tryCatch(get_cxl_id_by_label(graph, link_label), error = function(e) NULL)
      if (!is.null(link_info)) {
        link_cxl_id <- link_info$cxl_id
      } else {
        graph <- add_linkphrase(graph, label = link_label)
        link_cxl_id <- get_cxl_id_by_label(graph, link_label)$cxl_id
      }
    } else {
      graph <- add_linkphrase(graph, label = link_label)
      link_cxl_id <- get_cxl_id_by_label(graph, link_label)$cxl_id
    }

    # Connect them
    graph <- add_connection(graph, from_cxl_id = from_cxl_id, to_cxl_id = link_cxl_id)
    graph <- add_connection(graph, from_cxl_id = link_cxl_id, to_cxl_id = to_cxl_id)
  }

  return(graph)
}
