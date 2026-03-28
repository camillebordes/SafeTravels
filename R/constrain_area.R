#' Constrain Accessible Area Around a Route
#'
#' Computes a constrained spatial area around a given route based on travel
#' duration and movement speed, and identifies nearby shelters within a
#' specified safety distance.
#'
#' @param route_sf An `sf` object representing the route. Must contain either a `duration` column (in minutes) or a `time_weighted` column (in seconds).
#' @param shelters_sf An `sf` object containing shelter locations as point geometries.
#' @param move_speed Numeric. Movement speed (distance per second) used to estimate reachable distance from the route.
#' @param safe_dist Numeric. Buffer distance (in meters) applied around selected shelters.
#'
#' @details
#' The function:
#' \itemize{
#'   \item Computes total route duration.
#'   \item Derives a maximum allowable deviation distance from the route.
#'   \item Projects spatial data to EPSG:3857 for distance calculations.
#'   \item Filters shelters within the computed distance threshold.
#'   \item Generates buffers around selected shelters.
#'   \item Extracts a bounding box enclosing relevant shelters.
#' }
#'
#' @return A named list with the following elements:
#' \describe{
#'   \item{bbox}{Bounding box (`sf::st_bbox`) of relevant shelters (EPSG:4326).}
#'   \item{shelters_road}{Filtered shelters within maximum distance (projected CRS).}
#'   \item{shelters_zone}{Shelters within the bounding box (EPSG:4326).}
#'   \item{shelters_buff}{Buffered shelter geometries (`sf` object).}
#' }
#'
#' @importFrom sf st_transform st_distance st_buffer st_bbox st_coordinates
#' @importFrom dplyr summarise filter mutate
#'
#' @examples
#' \dontrun{
#' result <- constrain_area(route_sf, shelters_sf, move_speed = 1.2, safe_dist = 50)
#' }
#'
#' @export
constrain_area <- function(route_sf, shelters_sf, move_speed, safe_dist) {

   if ("duration" %in% colnames(route_sf)) {
     base_duration <- route_sf$duration * 60
   } else {
     base_duration <- sum(route_sf$time_weighted, na.rm = TRUE)
   }

  # Find maximal distance from route
  max_duration <- base_duration * 0.2
  max_dist <- min(c(1000, max_duration * move_speed))

  # Route and shelter projection
  shelters_proj  <- sf::st_transform(shelters_sf, 3857)
  route_proj     <- sf::st_transform(route_sf, 3857)
  if ("time_weighted" %in% colnames(route_sf)) {
    route_proj <- route_proj %>%
      dplyr::summarise(total_duration = sum(time_weighted, na.rm = TRUE),
                       do_union = TRUE)
  }

  # Compute distance from each shelter to route
  dist_to_route <- sf::st_distance(shelters_proj, route_proj)
  shelters_proj$dist_route <- as.numeric(dist_to_route)

  # Keep relevant shelters
  shelters_road <- shelters_proj %>% dplyr::filter(.data$dist_route <= max_dist)
  shelters_buff <- sf::st_buffer(sf::st_transform(shelters_road, 4326), safe_dist)
  bbox <- sf::st_bbox(sf::st_transform(shelters_road, 4326))

  shelter_coords <- sf::st_coordinates(shelters_sf)
  shelters_zone <- sf::st_transform(shelters_sf, 4326) %>%
    dplyr::mutate(X = shelter_coords[,1],
                  Y = shelter_coords[,2]) %>%
    dplyr::filter(between(.data$X, bbox$xmin, bbox$xmax),
                  between(.data$Y, bbox$ymin, bbox$ymax))

  return(list(bbox = bbox,
              shelters_road = shelters_road,
              shelters_zone = shelters_zone,
              shelters_buff = shelters_buff))

}
