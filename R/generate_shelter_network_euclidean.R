#' Generate Euclidean Shelter Network
#'
#' Computes the fully connected network of shelters and endpoints of an itinerary using
#' Euclidean distances as edge weights.
#'
#' @param nodes_sf An `sf` object containing shelter nodes. Must include only two columns: `id` (unique identifier) and `geometry` (point geometries).
#' @param start_sf An `sf` point object representing the start location.
#' @param end_sf An `sf` point object representing the end location.
#'
#' @details
#' The function:
#' \itemize{
#'   \item Validates that `nodes_sf` contains only `id` and `geometry` columns.
#'   \item Initializes nodes with start and end points.
#'   \item Computes Euclidean distances between:
#'     \itemize{
#'       \item Start/end points and all shelter nodes.
#'       \item All pairs of shelter nodes (fully connected graph).
#'     }
#'   \item Constructs an edge list with corresponding weights.
#'   \item Combines nodes into a single structure.
#' }
#'
#' @return A named list with the following elements:
#' \describe{
#'   \item{edges}{A `data.frame` containing edge definitions with columns `from`, `to`, and `weight`.}
#'   \item{nodes}{An `sf` object containing all nodes (start, end, and shelters).}
#' }
#'
#' @importFrom sf st_coordinates
#' @importFrom dplyr bind_rows
#'
#' @examples
#' \dontrun{
#' net <- generate_shelter_network_euclidean(nodes_sf, start_sf, end_sf)
#' }
#'
#' @export
generate_shelter_network_euclidean <- function(nodes_sf, start_sf, end_sf) {

  if (any(!(colnames(nodes_sf) %in% c("id", "geometry")))) {
    stop("nodes_sf must contain columns 'id' and 'geometry' only.")
  }

  edges <- list()
  nodes <- list(rbind(cbind(id = "pt_0", geometry = start_sf),
                      cbind(id = "pt_1", geometry = end_sf)))
  coords <- sf::st_coordinates(nodes_sf, 4326)

  for (point in c(start_sf, end_sf)) {
    pt_coord <- sf::st_coordinates(point, crs = 4326)
    weights <- sqrt((pt_coord[,1] - coords[,1])^2 + (pt_coord[,2] - coords[,2])^2)

    edges[[length(edges) + 1]] <- data.frame(
      from = paste0("pt_", length(edges)),
      to = nodes_sf$id,
      weight = weights)
  }

  for (i in 1:nrow(nodes_sf)) {
    from <- nodes_sf$id[i]
    to <- nodes_sf$id[-i]
    weights <- sqrt((coords[(-i),1] - coords[i,1])^2 + (coords[(-i),2] - coords[i,2])^2)

    edges[[length(edges) + 1]] <- data.frame(
      from = from,
      to = to,
      weight = weights)

    nodes[[length(nodes) + 1]] <- nodes_sf[i, c("id", "geometry")]
  }

  edges <- dplyr::bind_rows(edges)
  nodes <- dplyr::bind_rows(nodes)

  return(list(edges = edges, nodes = nodes))

}
