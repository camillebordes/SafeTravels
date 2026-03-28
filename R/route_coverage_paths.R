#' Compute Portions of a Graph Within a Safe Distance of Shelters
#'
#' Detects which edges of a route or graph fall within a specified safe distance
#' from a set of shelters. This function works with both `sf` route objects and
#' `dodgr` graph objects. Distances are computed using path distances along
#' the network rather than straight-line (Euclidean) distances.
#'
#' @param graph A `dodgr` graph representing routes and walking paths, usually derived from OpenStreetMap data.
#' @param route_sf Optional. An `sf` object representing a route (LINESTRING).
#' @param shelters_sf An `sf` object containing point locations of shelters.
#' @param safe_dist Numeric. Distance in meters defining the safe zone around shelters.
#' @param move_speed Numeric. Average speed of movement (e.g., walking speed in m/s).
#' @param profile Character. Transportation profile used to compute times along the routes.
#'
#' @details
#' The function:
#' \itemize{
#'   \item Computes the shortest path distances from each edge to nearby shelters.
#'   \item Classifies edges as "safe", "unsafe", or "tbd" based on their proximity.
#'   \item Generates intermediate nodes for edges in the "tbd" category to better
#'         represent partial coverage by the safe distance.
#'   \item Returns both a spatial `sf` linestring object and an updated `dodgr` graph.
#' }
#'
#' @return A list containing:
#' \itemize{
#'   \item `edges_sf`: An `sf` object with LINESTRING geometries and edge status.
#'   \item `graph`: A `dodgr` graph object updated with safe/unsafe edges.
#'   \item `edges`: A data frame of edges including `from_id`, `to_id`, distance, time, and status.
#' }
#'
#' @examples
#' \dontrun{
#' # Set parameters
#' safe_dist <- 50
#' move_speed <- 1.39 # walking speed in m/s
#'
#' # Generate OSM graph
#' bbox <- c(34.7818, 32.0853, 34.7913, 32.0732)
#' osm_data <- opq(bbox = bbox) %>%
#'   add_osm_feature(key = "highway") %>%
#'   osmdata_sc()
#' graph <- dodgr::weight_streetnet(osm_data, wt_profile = "foot")
#'
#' # Generate route and shelters
#' start_sf <- sf::st_as_sf(
#'   data.frame(lon = 34.7818, lat = 32.0853),
#'   coords = c("lon","lat"), crs = 4326
#' )
#' end_sf <- sf::st_as_sf(
#'   data.frame(lon = 34.7913, lat = 32.0732),
#'   coords = c("lon","lat"), crs = 4326
#' )
#' route_sf <- osrm::osrmRoute(src = start_sf, dst = end_sf, osrm.profile = "foot") |>
#'   sf::st_transform(3857)
#'
#' buffer_area <- sf::st_buffer(route_sf, dist = 0.01)
#' random_points <- sf::st_sample(buffer_area, size = 10)
#' shelters_sf <- sf::st_sf(geometry = random_points)
#'
#' # Compute coverage along the graph
#' result <- route_coverage_paths(graph, route_sf, shelters_sf, safe_dist, move_speed, profile = "foot")
#' }
#'
#' @export
route_coverage_paths <- function(graph, route_sf=NULL, shelters_sf, safe_dist, move_speed, profile) {

  colnames(graph)[c(1:3)] <- c("from_id", "to_id", "edge_id")

  # Subset list of shelters and start and end points when route_sf is provided
  shelters_near <- sf::st_transform(shelters_sf, 3857)
  if (!is.null(route_sf)) {

    base_duration <- route_sf$duration * 60
    max_dist <- base_duration * move_speed * 1.5
    route_proj     <- sf::st_transform(route_sf, 3857)
    shelters_proj  <- sf::st_transform(shelters_sf, 3857)

    # Compute distance from each shelter to route
    dist_to_route <- sf::st_distance(shelters_proj, route_proj)
    shelters_proj$dist_route <- as.numeric(dist_to_route)

    # Keep relevant shelters
    shelters_near <- shelters_proj %>% dplyr::filter(dist_route <= max_dist)

  }

  shelter_coords <- sf::st_coordinates(sf::st_transform(shelters_near, 4326))
  vertices <- dodgr::dodgr_vertices(graph)
  shelter_ids <- vertices$id[dodgr::match_pts_to_verts(vertices, shelter_coords)]

  dists <- dodgr::dodgr_dists(graph, from = shelter_ids)
  suppressWarnings({min_dists <- apply(dists, 2, min, na.rm = TRUE)})

  edges <- graph
  edges$d_from <- unname(min_dists[match(edges$from_id, names(min_dists))])
  edges$d_to <- unname(min_dists[match(edges$to_id, names(min_dists))])

  edges$d_from[is.na(edges$d_from)] <- Inf
  edges$d_to[is.na(edges$d_to)] <- Inf

  # 4. FIND SAFE/UNSAFE EDGES
  edges$f1 <- (safe_dist - edges$d_from) / edges$d_weighted
  edges$f2 <- (safe_dist - edges$d_to) / edges$d_weighted
  edges$status <- ifelse(edges$f1>=1 | edges$f2>=1, "safe",
                         ifelse(edges$f1<=0 & edges$f2<=0, "unsafe", "tbd"))

  # 5. GENERATE NEW NODES
  for (i in which(edges$status == "tbd")) {

    fractions <- c(edges$f1[i], edges$f2[i])
    distances <- c(edges$d_from[i], edges$d_to[i])
    f1 <- edges$f1[i]
    f2 <- edges$f2[i]

    if (sum(fractions, na.rm=TRUE)>=1) {

      f <- fractions[which.max(distances)]
      new_lon <- edges$.vx0_x[i] + f * (edges$.vx1_x[i] - edges$.vx0_x[i])
      new_lat <- edges$.vx0_y[i] + f * (edges$.vx1_y[i] - edges$.vx0_y[i])

      new_edge1 <- edges[i,]
      new_edge1$edge_id <- paste0(new_edge1$edge_id, "_1")
      new_edge1$to_id <- paste0("node_", round(new_lon, 5), round(new_lat, 5))
      new_edge1$.vx1_x <- new_lon
      new_edge1$.vx1_y <- new_lat
      new_edge1$status <- "safe"
      new_edge1$d_weighted <- 0
      new_edge1$time_weighted <- new_edge1$time_weighted * f

      new_edge2 <- edges[i,]
      new_edge2$edge_id <- paste0(new_edge1$edge_id, "_2")
      new_edge1$from_id <- paste0("node_", round(new_lon, 5), round(new_lat, 5))
      new_edge2$.vx0_x <- new_lon
      new_edge2$.vx0_y <- new_lat
      new_edge2$status <- "safe"
      new_edge2$d_weighted <- 0
      new_edge2$time_weighted <- new_edge2$time_weighted * (1 - f)

      edges <- rbind(edges, rbind(new_edge1, new_edge2))

    } else {

      new_lon1 <- edges$.vx0_x[i] + f1 * (edges$.vx1_x[i] - edges$.vx0_x[i])
      new_lat1 <- edges$.vx0_y[i] + f1 * (edges$.vx1_y[i] - edges$.vx0_y[i])

      new_edge1 <- edges[i,]
      new_edge1$edge_id <- paste0(new_edge1$edge_id, "_1")
      new_edge1$to_id <- paste0("node_", round(new_lon1, 5), round(new_lat1, 5))
      new_edge1$.vx1_x <- new_lon1
      new_edge1$.vx1_y <- new_lat1
      new_edge1$status <- "safe"
      new_edge1$d_weighted <- 0
      new_edge1$time_weighted <- new_edge1$time_weighted * f1

      new_lon2 <- edges$.vx0_x[i] + (1 - f2) * (edges$.vx1_x[i] - edges$.vx0_x[i])
      new_lat2 <- edges$.vx0_y[i] + (1 - f2) * (edges$.vx1_y[i] - edges$.vx0_y[i])

      new_edge2 <- edges[i,]
      new_edge2$edge_id <- paste0(new_edge2$edge_id, "_2")
      new_edge1$from_id <- paste0("node_", round(new_lon2, 5), round(new_lat2, 5))
      new_edge2$.vx0_x <- new_lon2
      new_edge2$.vx0_y <- new_lat2
      new_edge2$status <- "safe"
      new_edge2$d_weighted <- 0
      new_edge2$time_weighted <- new_edge2$time_weighted * f2

      new_edge3 <- edges[i,]
      new_edge3$edge_id <- paste0(new_edge3$edge_id, "_3")
      new_edge1$from_id <- paste0("node_", round(new_lon1, 5), round(new_lat1, 5))
      new_edge1$to_id   <- paste0("node_", round(new_lon2, 5), round(new_lat2, 5))
      new_edge3$.vx0_x <- new_edge1$.vx1_x
      new_edge3$.vx0_y <- new_edge1$.vx1_y
      new_edge3$.vx1_x <- new_edge2$.vx0_x
      new_edge3$.vx1_y <- new_edge2$.vx0_y
      new_edge3$status <- "unsafe"
      new_edge3$d_weighted <- new_edge3$d_weighted * (1 - f1 - f2)
      new_edge3$time_weighted <- new_edge3$time_weighted * (1 - f1 - f2)

      edges <- rbind(edges, rbind(new_edge1, rbind(new_edge2, new_edge3)))

    }

  }

  edges <- edges[-which(edges$status == "tbd"),]

  graph_long <- edges %>%
    dplyr::select(edge_id, from_id, to_id, d_weighted, time_weighted, status, .vx0_x, .vx1_x, .vx0_y, .vx1_y) %>%
    tidyr::pivot_longer(
      cols = c(.vx0_x, .vx1_x, .vx0_y, .vx1_y),
      names_to = c("type", ".value"),
      names_sep = "_")

  edges_sf <- sfheaders::sf_linestring(
    obj = graph_long,
    x = "x",
    y = "y",
    linestring_id = "edge_id",
    keep = TRUE)

  sf::st_crs(edges_sf) <- 4326

  new_graph <- edges[,which(colnames(edges) %in% colnames(graph))]
  edges <- edges %>% dplyr::select(from_id, to_id, edge_id, d_weighted, time_weighted, status)

  return(list(edges_sf = edges_sf, graph = new_graph, edges = edges))

}
