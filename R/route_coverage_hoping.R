#' Compute Route Coverage via Shelter-to-Shelter Hopping
#'
#' Identifies a subset of route edges that connect shelters based on a filtered
#' shelter network, using shortest paths and edge betweenness to guide selection.
#'
#' @param edges_sf A list-like object containing:
#'   \itemize{
#'     \item `edges_sf`: An `sf` object of route edges (LINESTRING geometries).
#'     \item `graph`: A `data.frame` representing the full network structure.
#'     \item `edges`: A `data.frame` with edge attributes including weights and status.
#'   }
#' @param filtered_network An `sfnetwork` object representing a filtered shelter network.
#' @param start_sf An `sf` point object representing the start location (currently unused).
#' @param end_sf An `sf` point object representing the end location (currently unused).
#'
#' @details
#' The function:
#' \itemize{
#'   \item Extracts node and edge tables from the filtered shelter network.
#'   \item Computes edge betweenness centrality to identify important shelter connections.
#'   \item Filters edges with non-zero betweenness.
#'   \item Converts the route edges into an `sfnetwork` object.
#'   \item Computes shortest paths between connected shelters using weighted distances.
#'   \item Aggregates unique edge IDs involved in these paths.
#'   \item Filters the original graph to retain only relevant edges.
#'   \item Reconstructs the spatial representation of the resulting subnetwork.
#' }
#'
#' @return A named list with the following elements:
#' \describe{
#'   \item{edges_sf}{An `sf` object of selected route edges (LINESTRING geometries).}
#'   \item{graph}{A `data.frame` representing the filtered graph structure.}
#'   \item{edges}{A `data.frame` of selected edges with attributes.}
#' }
#'
#' @importFrom dplyr mutate filter select row_number pull
#' @importFrom tidyr pivot_longer
#' @importFrom sfnetworks as_sfnetwork st_network_paths activate
#' @importFrom igraph as.igraph edge_betweenness E
#' @importFrom sfheaders sf_linestring
#' @importFrom sf st_crs
#'
#' @examples
#' \dontrun{
#' res <- route_coverage_hoping(edges_sf, filtered_network, start_sf, end_sf)
#' }
#'
#' @export
route_coverage_hoping <- function(edges_sf, filtered_network, start_sf, end_sf) {

  # Prepare filtered network of shelters
  nodes_fn <- filtered_network %>% sfnetworks::activate("nodes") %>% as.data.frame()
  edges_fn <- filtered_network %>% sfnetworks::activate("edges") %>% as.data.frame() %>%
    dplyr::mutate(from_id = nodes_fn$id[from],
                  to_id = nodes_fn$id[to],
                  edge_btwn = igraph::edge_betweenness(as.igraph(filtered_network),
                                           weights = igraph::E(as.igraph(filtered_network))$weight,
                                           directed = FALSE)) %>%
    dplyr::filter(edge_btwn > 0)

  # Find shortest paths between shelters in OSM graph
  net <- sfnetworks::as_sfnetwork(edges_sf$edges_sf, directed = FALSE)
  edge_ids <- c()
  for (i in 1:nrow(edges_fn)) {

    paths <- sfnetworks::st_network_paths(net,
                                          from = edges_fn$from[i],
                                          to = edges_fn$to[i],
                                          weights = edges_sf$edges$d_weighted)

    edge_ids <- c(
      edge_ids,
      setdiff(paths %>%
        dplyr::pull(edge_paths) %>%
        unlist(),
        edge_ids))

  }

  # Prepare outputs
  edges <- edges_sf$edges %>%
    dplyr::mutate(id = row_number()) %>%
    dplyr::filter(id %in% edge_ids)

  new_graph <- edges_sf$graph %>%
    dplyr::mutate(status = edges_sf$edges$status) %>%
    dplyr::filter(edge_id %in% edges$edge_id) %>%
    dplyr::select(edge_id, from_id, to_id, d_weighted, time_weighted, status, .vx0_x, .vx1_x, .vx0_y, .vx1_y)

  graph_long <- new_graph %>%
    tidyr::pivot_longer(
      cols = c(.vx0_x, .vx1_x, .vx0_y, .vx1_y),
      names_to = c("type", ".value"),
      names_sep = "_")

  new_graph <- new_graph[,which(colnames(new_graph) %in% colnames(edges_sf$graph))]

  edges_sf <- sfheaders::sf_linestring(
    obj = graph_long,
    x = "x",
    y = "y",
    linestring_id = "edge_id",
    keep = TRUE)

  sf::st_crs(edges_sf) <- 4326

  return(list(edges_sf = edges_sf, graph = new_graph, edges = edges))

}
