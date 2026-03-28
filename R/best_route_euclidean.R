#' Find Best Route Based on Euclidean Shelter Coverage
#'
#' Computes an alternative route between two points that maximizes coverage
#' of nearby shelters, using Euclidean distance as the evaluation metric.
#'
#' @param route_sf An `sf` object representing the original route.
#' @param shelters_sf An `sf` object containing shelter locations (point geometries).
#' @param safe_dist Numeric. Maximum distance (in meters) at which a shelter is considered accessible from the route.
#' @param profile Character. Routing profile used by `osrm` (e.g., `"foot"`, `"bicycle"`, `"motorcar"`). Defaults to `"foot"`.
#'
#' @details
#' The function:
#' \itemize{
#'   \item Extracts start and end points from the input route.
#'   \item Computes a baseline shelter coverage score for the original route.
#'   \item Iterates over each shelter as a potential intermediate waypoint.
#'   \item Constructs candidate routes using `osrm::osrmRoute()` via each shelter.
#'   \item Filters candidate routes based on total duration constraints.
#'   \item Evaluates each candidate using `route_coverage_euclidean()`.
#'   \item Selects the route maximizing shelter coverage.
#' }
#'
#' @return A named list with the following elements:
#' \describe{
#'   \item{best_score}{Numeric. Best shelter coverage score achieved.}
#'   \item{best_route}{An `sf` object representing the optimal route.}
#' }
#'
#' @note
#' This function assumes the existence of a `route_coverage_euclidean()` function
#' and a predefined `max_duration` constraint in the environment.
#'
#' @importFrom sf st_coordinates st_sfc st_point st_crs st_sf st_transform st_as_sf
#' @importFrom osrm osrmRoute
#'
#' @examples
#' \dontrun{
#' res <- best_route_euclidean(route_sf, shelters_sf, safe_dist = 100)
#' res$best_route
#' }
#'
#' @export
#'
best_route_euclidean <- function(route_sf, shelters_sf, safe_dist, profile=c("foot", "horse", "wheelchair", "bicycle", "moped",
                                                                             "motorcycle", "motorcar", "goods", "hgv", "psv")) {
  coords <- sf::st_coordinates(route_sf)
  start_point <- sf::st_sfc(sf::st_point(coords[1, 1:2]), crs = sf::st_crs(route_sf))
  end_point <- sf::st_sfc(sf::st_point(coords[nrow(coords), 1:2]), crs = sf::st_crs(route_sf))
  start_sf <- sf::st_sf(geometry = start_point)
  end_sf   <- sf::st_sf(geometry = end_point)

  max_duration <- route_sf$duration * 1.5

  best_route <- route_sf
  best_score <- route_coverage_euclidean(route_sf, shelters_sf, safe_dist)

  for(i in 1:nrow(shelters_sf)) {

    via <- sf::st_coordinates(sf::st_transform(shelters_sf, 4326))[i,]
    via_df <- data.frame(lon=via[1], lat=via[2])
    via_sf <- sf::st_as_sf(via_df, coords=c("lon","lat"), crs=4326)

    r1 <- osrm::osrmRoute(src = start_sf, dst = via_sf, osrm.profile=profile)
    r2 <- osrm::osrmRoute(src = via_sf, dst = end_sf, osrm.profile=profile)

    total_duration <- (r1$duration + r2$duration) * 60

    if(total_duration <= max_duration) {

      route_candidate <- rbind(r1, r2)
      score <- route_coverage_euclidean(route_candidate, shelters_sf, safe_dist)

      if(score > best_score) {
        best_score <- score
        best_route <- route_candidate
      }
    }
  }

  return(list(best_score = best_score, best_route = best_route))

}
