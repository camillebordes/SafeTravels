#' Select Connectivity Threshold for Shelter Network
#'
#' Evaluates multiple edge-weight quantile thresholds to help select an
#' appropriate connectivity level for a shelter network, based on network
#' metrics and visual diagnostics.
#'
#' @param edges A `data.frame` or `sf` object representing network edges. Must contain a `weight` column.
#' @param nodes An `sf` object representing network nodes. Must include an `id` column.
#'
#' @details
#' The function:
#' \itemize{
#'   \item Iterates over a sequence of quantile thresholds (0.01 to 0.25).
#'   \item For each threshold, filters the network using
#'     `filter_shelter_network()`.
#'   \item Collects key metrics:
#'     \itemize{
#'       \item Mean edge weight
#'       \item Modularity (from MST community detection)
#'       \item Mean network distance
#'     }
#'   \item Aggregates results into a single data frame.
#'   \item Generates two diagnostic plots:
#'     \itemize{
#'       \item Modularity vs. quantile
#'       \item Mean distance vs. quantile
#'     }
#' }
#'
#' @return A named list with the following elements:
#' \describe{
#'   \item{connectivity}{A `data.frame` summarizing metrics across quantiles.}
#'   \item{plot1}{A `ggplot2` object showing modularity vs. quantile.}
#'   \item{plot2}{A `ggplot2` object showing mean distance vs. quantile.}
#' }
#'
#' @importFrom dplyr bind_rows
#' @importFrom ggplot2 ggplot aes geom_step geom_point scale_color_viridis_c ylab xlab theme_bw
#'
#' @examples
#' \dontrun{
#' res <- pick_connectivity_threshold(edges, nodes)
#' res$plot1
#' res$plot2
#' }
#'
#' @export
pick_connectivity_threshold <- function(edges, nodes) {

  connect <- list()

  for (q in seq(0.01, 0.25, 0.01)) {

    filtered_net <- filter_shelter_network(edges, nodes, q)

    connect[[length(connect) + 1]] <- data.frame(quantile = q,
                                                 weight = filtered_net$weight,
                                                 modularity = filtered_net$modularity,
                                                 mean_distance = filtered_net$mean_distance)

  }

  connect <- dplyr::bind_rows(connect)

  plot1 <- ggplot2::ggplot(connect,
                           ggplot2::aes(x = quantile,
             y = modularity,
             color = weight)) +
    ggplot2::geom_step() +
    ggplot2::geom_point() +
    ggplot2::scale_color_viridis_c(name = "Average edge weight") +
    ggplot2::ylab("MST modularity") +
    ggplot2::xlab("Edge weight quantile") +
    ggplot2::theme_bw()

  plot2 <- ggplot2::ggplot(connect,
                           ggplot2::aes(x = quantile,
                      y = mean_distance,
                      color = weight)) +
    ggplot2::geom_step() +
    ggplot2::geom_point() +
    ggplot2::scale_color_viridis_c(name = "Average edge weight") +
    ggplot2::ylab("Average path length") +
    ggplot2::xlab("Edge weight quantile") +
    ggplot2::theme_bw()

  return (list(connectivity = connect,
               plot1 = plot1,
               plot2 = plot2))

}
