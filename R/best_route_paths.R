#' Find Best Route Based on Network Path Distance
#'
#' Computes the optimal route between two points on a network using a custom
#' weighted distance (`d_weighted`), typically reflecting shelter accessibility
#' or safety constraints.
#'
#' @param edges_sf An `sf` object representing network edges. Must include a `d_weighted` column used as edge weights.
#' @param route_sf Optional. An `sf` object representing an initial route. Used to derive start and end points if `start_sf` and `end_sf` are not provided.
#' @param start_sf Optional. An `sf` point object representing the start location.
#' @param end_sf Optional. An `sf` point object representing the end location.
#'
#' @details
#' The function:
#' \itemize{
#'   \item Determines start and end points from `route_sf` if not explicitly provided.
#'   \item Converts the edge set into an `sfnetwork` object.
#'   \item Computes the shortest path using `d_weighted` as the cost metric.
#'   \item Extracts the sequence of edges forming the optimal route.
#'   \item Returns the resulting route as an `sf` object.
#' }
#'
#' @return
#' An `sf` object representing the best route (LINESTRING geometries), or `NULL`
#' if no valid path is found.
#'
#' @importFrom sf st_coordinates st_sfc st_point st_as_sf
#' @importFrom dplyr pull slice
#' @importFrom sfnetworks as_sfnetwork st_network_paths activate
#'
#' @examples
#' \dontrun{
#' best_route <- best_route_paths(edges_sf, route_sf)
#' }
#'
#' @export
best_route_paths <- function(edges_sf, route_sf = NULL, start_sf = NULL, end_sf = NULL) {

  # 1. Define your start and end points of initial route
  if (is.null(start_sf) && is.null(end_sf)) {
    coords <- sf::st_coordinates(route_sf)
    start_sf <- sf::st_sfc(sf::st_point(as.numeric(coords[1, 1:2])), crs = 4326)
    end_sf <- sf::st_sfc(sf::st_point(as.numeric(coords[nrow(coords), 1:2])), crs = 4326)
  }

  net <- sfnetworks::as_sfnetwork(edges_sf, directed = FALSE)

  # 2. Compute the path using your custom 'd_weighted' column
  paths <- sfnetworks::st_network_paths(
    net,
    from = start_sf,
    to = end_sf,
    weights = "d_weighted")

  # 3. Extract the edge indices of the best route
  route_indices <- paths %>%
    dplyr::pull(edge_paths) %>%
    unlist()

  if (length(route_indices) == 0) {

    return(NULL)

  } else {

    # 4. Filter the network to get just the route as an sf object
    best_route_sf <- net %>%
      sfnetworks::activate("edges") %>%
      dplyr::slice(route_indices) %>%
      sf::st_as_sf()

    return(best_route_sf)

  }

}
