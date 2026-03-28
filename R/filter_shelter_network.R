#' Filter and Analyze Shelter Network
#'
#' Filters a shelter network based on edge weight quantiles, constructs a network,
#' computes its minimum spanning tree, and evaluates basic network metrics.
#'
#' @param edges An `sf` object representing network edges. Must contain a `weight` column.
#' @param nodes An `sf` object representing network nodes. Must contain a unique `id` column.
#' @param quantile Numeric between 0 and 1. Quantile threshold used to filter edges by weight.
#'
#' @details
#' The function:
#' \itemize{
#'   \item Computes a weight threshold based on the specified quantile.
#'   \item Filters edges whose weights are below or equal to the threshold.
#'   \item Constructs an undirected `sfnetwork` object from the filtered edges and nodes.
#'   \item Computes the minimum spanning tree (MST) of the network.
#'   \item Detects communities using the Louvain algorithm.
#'   \item Calculates network modularity and mean node-to-node distance.
#' }
#'
#' @return A named list with the following elements:
#' \describe{
#'   \item{network}{An `sfnetwork` object built from filtered edges and nodes.}
#'   \item{minimal_spanning_tree}{The minimum spanning tree (`sfnetwork` object).}
#'   \item{weight}{Mean weight of the filtered edges.}
#'   \item{modularity}{Modularity score of the detected communities.}
#'   \item{mean_distance}{Mean shortest-path distance between nodes in the network.}
#' }
#'
#' @importFrom dplyr filter mutate
#' @importFrom sfnetworks sfnetwork activate
#' @importFrom tidygraph group_louvain
#' @importFrom igraph modularity V mean_distance as.igraph
#'
#' @examples
#' \dontrun{
#' result <- filter_shelter_network(edges, nodes, quantile = 0.25)
#' }
#'
#' @export
filter_shelter_network <- function(edges, nodes, quantile) {

    threshold <- stats::quantile(edges$weight, quantile)
    edges1 <- edges %>% dplyr::filter(.data$weight <= threshold)
    edge_weights <- mean(edges1$weight, na.rm = TRUE)

    net <- sfnetworks::sfnetwork(nodes = nodes,
                                 edges = edges1,
                                 directed = FALSE,
                                 node_key = "id")

    mst <- net |>
      sfnetworks::activate("edges") |>
      tidygraph::convert(to_minimum_spanning_tree, weights = weight)

    memberships <- mst|>
      sfnetworks::activate("nodes") |>
      dplyr::mutate(community = group_louvain())

    mod_score = igraph::modularity(memberships, membership = igraph::V(memberships)$community)
    mean_dist = igraph::mean_distance(as.igraph(net), weights = NULL, directed = FALSE)

    return(list(network = net,
                minimal_spanning_tree = mst,
                weight = edge_weights,
                modularity = mod_score,
                mean_distance = mean_dist))

}
