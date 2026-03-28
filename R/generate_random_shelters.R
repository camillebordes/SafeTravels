#' Generate Random Shelter Locations from OSM Data
#'
#' Generates random shelter locations by sampling points from OpenStreetMap (OSM)
#' highway features within the bounding box defined by start and end locations.
#'
#' @param start_sf An `sf` object representing the start location (point geometry).
#' @param end_sf An `sf` object representing the end location (point geometry).
#' @param n_shelters Integer. Number of random shelter points to generate.
#'
#' @details
#' The function:
#' \itemize{
#'   \item Computes a bounding box enclosing the start and end locations.
#'   \item Queries OpenStreetMap for features with the `highway` tag within the bounding box.
#'   \item Extracts OSM point features from the query result.
#'   \item Randomly samples a specified number of points.
#'   \item Converts sampled points into an `sf` object representing shelters.
#' }
#'
#' @return An `sf` object containing randomly sampled shelter point geometries.
#'
#' @importFrom sf st_bbox st_as_sf st_sf
#' @importFrom osmdata opq add_osm_feature osmdata_sf
#' @importFrom dplyr slice_sample
#'
#' @examples
#' \dontrun{
#' shelters <- generate_random_shelters(start_sf, end_sf, n_shelters = 50)
#' }
#'
#' @export
generate_random_shelters <- function(start_sf, end_sf, n_shelters) {

  bbox <- sf::st_bbox(sf::st_as_sf(rbind(start_sf, end_sf)))

  osm_data <- osmdata::opq(bbox = bbox) %>%
    osmdata::add_osm_feature(key = "highway") %>%
    osmdata::osmdata_sf()

  random_points <- osm_data$osm_points %>% dplyr::slice_sample(n = n_shelters)

  shelters_sf <- sf::st_sf(geometry = random_points)

  return(shelters_sf)

}
