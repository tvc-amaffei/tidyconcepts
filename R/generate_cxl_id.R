# Helper function to generate unique CXL-style ID
#' Generate a CXL-Compatible ID
#'
#' Creates a pseudo-random ID mimicking the structure of those used in
#' CmapTools CXL files (e.g., "21R11M93G-PP6D6Z-2FP"). This ID is suitable
#' for use in concept and linking-phrase elements.
#'
#' @return A string representing a unique CXL-style ID.
#' @export
#'
#' @examples
#' generate_cxl_id()
#' #> "J9L2K8HG-PQ9WXA-317"
generate_cxl_id <- function() {
  paste0(
    toupper(paste0(sample(c(LETTERS, 0:9), 8, replace = TRUE), collapse = "")), "-",
    toupper(paste0(sample(c(LETTERS, 0:9), 6, replace = TRUE), collapse = "")), "-",
    sample(100:999, 1)
  )
}

