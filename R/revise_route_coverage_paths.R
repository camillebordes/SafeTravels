#' Revise Route Coverage Paths Based on Shelter Accessibility
#'
#' Updates a route network by evaluating edge safety relative to shelter
#' accessibility, splitting edges where necessary, and classifying them as
#' safe or unsafe.
#'
#' @param edges_sf A list-like object containing at least:
#'   \itemize{
#'     \item `graph`: A `data.frame` representing the network edges (e.g., from `dodgr`).
#'     \item `edges`: Additional edge metadata including a `status` column.
#'   }
#' @param shelters_sf1 An `sf` object of existing shelter locations.
#' @param new_shelters An `sf` object of newly added shelter locations.
#' @param safe_dist Numeric. Maximum safe distance to a shelter (in map units).
#' @param move_speed Numeric. Movement speed (currently not directly used but may
#'   inform distance interpretation).
#' @param profile Character. Routing profile (currently unused but included for extensibility).
#'
#' @details
#' The function:
#' \itemize{
#'   \item Matches shelter coordinates to graph vertices using `dodgr`.
#'   \item Computes shortest-path distances from shelters to all vertices.
#'   \item Identifies edges requiring revision based on proximity to shelters.
#'   \item Classifies edges as:
#'     \itemize{
#'       \item `"safe"`: Fully within safe distance
#'       \item `"unsafe"`: Outside safe distance
#'       \item `"tbd"`: Requires splitting
#'     }
#'   \item Splits partially safe edges into new segments with interpolated coordinates.
#'   \item Reconstructs the graph with updated edge geometries and safety status.
#'   \item Converts edge representations into an `sf` linestring object.
#' }
#'
#' @return A named list with the following elements:
#' \describe{
#'   \item{edges_sf}{An `sf` object of updated edge geometries (LINESTRING).}
#'   \item{graph}{A `data.frame` representing the updated graph structure.}
#'   \item{edges}{A `data.frame` with edge attributes including safety status.}
#' }
#'
#' @importFrom sf st_coordinates st_transform st_crs
#' @importFrom dplyr mutate select
#' @importFrom tidyr pivot_longer
#' @importFrom dodgr dodgr_vertices match_pts_to_verts dodgr_dists
#' @importFrom sfheaders sf_linestring
#'
#' @examples
#' \dontrun{
#' res <- revise_route_coverage_paths(edges_sf, shelters_sf1, new_shelters,
#'                                    safe_dist = 100, move_speed = 1.2,
#'                                    profile = "foot")
#' }
#'
#' @export
revise_route_coverage_paths <- function(edges_sf, shelters_sf1, new_shelters, safe_dist, move_speed, profile) {

  graph <- edges_sf$graph
  shelter_coords <- rbind(sf::st_coordinates(sf::st_transform(new_shelters, 4326)),
                          sf::st_coordinates(sf::st_transform(shelters_sf1, 4326)))
  vertices <- dodgr::dodgr_vertices(graph)
  shelter_ids <- vertices$id[dodgr::match_pts_to_verts(vertices, shelter_coords)]

  dists <- dodgr::dodgr_dists(graph, from = shelter_ids)
  suppressWarnings({min_dists <- apply(dists, 2, min, na.rm = TRUE)})

  loc_dists <- apply(dists, 2, function(x) unname(which.min(x)))
  new_dists <- sapply(loc_dists, function(x) x<=length(new_shelters[[1]]))
  nod_dists <- names(new_dists[new_dists == TRUE])
  new_dists <- min_dists[names(min_dists) %in% nod_dists]

  to_revise <- c(which(graph$from_id %in% names(new_dists)), which(graph$to_id %in% names(new_dists)))
  edges <- graph[to_revise,]
  graph <- graph[-to_revise,]
  edges$d_from <- unlist(unname(min_dists[match(edges$from_id, names(min_dists))]))
  edges$d_to <- unlist(unname(min_dists[match(edges$to_id, names(min_dists))]))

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
      new_edge1$.vx1_x <- new_lon
      new_edge1$.vx1_y <- new_lat
      new_edge1$status <- "safe"
      new_edge1$d_weighted <- 0 #new_edge1$d_weighted * f

      new_edge2 <- edges[i,]
      new_edge2$edge_id <- paste0(new_edge1$edge_id, "_2")
      new_edge2$.vx0_x <- new_lon
      new_edge2$.vx0_y <- new_lat
      new_edge2$status <- "safe"
      new_edge2$d_weighted <- 0 #new_edge2$d_weighted * (1 - f)

      edges <- rbind(edges, rbind(new_edge1, new_edge2))

    } else {

      new_edge1 <- edges[i,]
      new_edge1$edge_id <- paste0(new_edge1$edge_id, "_1")
      new_edge1$.vx1_x <- edges$.vx0_x[i] + f1 * (edges$.vx1_x[i] - edges$.vx0_x[i])
      new_edge1$.vx1_y <- edges$.vx0_y[i] + f1 * (edges$.vx1_y[i] - edges$.vx0_y[i])
      new_edge1$status <- "safe"
      new_edge1$d_weighted <- 0 #new_edge1$d_weighted * f1

      new_edge2 <- edges[i,]
      new_edge2$edge_id <- paste0(new_edge2$edge_id, "_2")
      new_edge2$.vx0_x <- edges$.vx0_x[i] + (1 - f2) * (edges$.vx1_x[i] - edges$.vx0_x[i])
      new_edge2$.vx0_y <- edges$.vx0_y[i] + (1 - f2) * (edges$.vx1_y[i] - edges$.vx0_y[i])
      new_edge2$status <- "safe"
      new_edge2$d_weighted <- 0 #new_edge2$d_weighted * f2

      new_edge3 <- edges[i,]
      new_edge3$edge_id <- paste0(new_edge3$edge_id, "_3")
      new_edge3$.vx0_x <- new_edge1$.vx1_x
      new_edge3$.vx0_y <- new_edge1$.vx1_y
      new_edge3$.vx1_x <- new_edge2$.vx0_x
      new_edge3$.vx1_y <- new_edge2$.vx0_y
      new_edge3$status <- "unsafe"
      new_edge3$d_weighted <- new_edge3$d_weighted * (1 - f1 - f2)

      edges <- rbind(edges, rbind(new_edge1, rbind(new_edge2, new_edge3)))

    }

  }

  edges <- edges[-which(edges$status == "tbd"),]
  edges <- rbind(graph %>% dplyr::mutate(status = edges_sf$edges$status[-to_revise]),
                 edges[,which(colnames(edges) %in% c(colnames(graph), "status"))])

  graph_long <- edges %>%
    dplyr::select(edge_id, from_id, to_id, d_weighted, status, .vx0_x, .vx1_x, .vx0_y, .vx1_y) %>%
    tidyr::pivot_longer(
      cols = c(.vx0_x, .vx1_x, .vx0_y, .vx1_y),
      names_to = c("type", ".value"),
      names_sep = "_")

  edges_sf <- sfheaders::sf_linestring(
    obj = graph_long[order(graph_long$edge_id),],
    x = "x",
    y = "y",
    linestring_id = "edge_id",
    keep = TRUE)

  sf::st_crs(edges_sf) <- 4326

  new_graph <- edges[,which(colnames(edges) %in% colnames(graph))]
  edges <- edges %>% dplyr::select(from_id, to_id, edge_id, d_weighted, status)

  return(list(edges_sf = edges_sf, graph = new_graph, edges = edges))

}
