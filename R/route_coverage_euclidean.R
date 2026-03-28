#' Compute Proportion of Route Within Safe Distance of Shelters
#'
#' Calculates the fraction of a route that lies within a specified safe distance
#' from a set of point locations (e.g., shelters). Distances are measured using
#' circular buffers around the shelter points.
#'
#' @param route_sf An `sf` object representing the route (LINESTRING geometries).
#' @param shelters_sf An `sf` object representing shelters (POINT geometries).
#' @param safe_dist Numeric. Distance in meters defining the safe zone around shelters.
#'
#' @details
#' The function:
#' \itemize{
#'   \item Transforms both route and shelters to a projected CRS (EPSG:3857) for accurate distance measurements.
#'   \item Creates circular buffers around each shelter of radius `safe_dist`.
#'   \item Unions all buffers to form a combined safe area.
#'   \item Computes the intersection of the route with the safe area.
#'   \item Returns the ratio of the route length inside the safe area to the total route length.
#' }
#'
#' @return Numeric. Fraction of the route length within the safe distance of shelters.
#'   Returns `0` if no portion of the route falls within the buffers.
#'
#' @importFrom sf st_transform st_buffer st_union st_length st_intersection
#'
#' @examples
#' \dontrun{
#' route_coverage_euclidean(route_sf, shelters_sf, safe_dist = 50)
#' }
#'
#' @export
route_coverage_euclidean <- function(route_sf, shelters_sf, safe_dist) {

  # Ensure the right projection system
  route_proj <- sf::st_transform(route_sf, 3857)
  shelters_proj <- sf::st_transform(shelters_sf, 3857)

  # safe_dist buffers
  shelter_buffers <- sf::st_buffer(shelters_proj, safe_dist)
  union_buffer <- sf::st_union(shelter_buffers)

  # Mesure the route length and part falling inside buffers
  route_length <- sum(sf::st_length(route_proj))
  suppressWarnings(inside_part <- sf::st_intersection(route_proj, union_buffer))

  if(nrow(inside_part) == 0) return(0)

  inside_length <- sum(sf::st_length(inside_part))

  return(as.numeric(inside_length / route_length))

}
