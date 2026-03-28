#' Constrain a dodgr Graph to a Bounding Box
#'
#' Restricts a `dodgr` graph to a rectangular spatial extent defined by a bounding box.
#'
#' @param graph A `data.frame` or `dodgr` graph object containing edge coordinates. Must include columns `.vx0_x`, `.vx0_y`, `.vx1_x`, `.vx1_y`.
#' @param bbox A bounding box defining the area of interest. Can be either:
#'   \itemize{
#'     \item An `sf::st_bbox` object, or
#'     \item A named vector with elements `xmin`, `xmax`, `ymin`, `ymax`.
#'   }
#'
#' @details
#' The function:
#' \itemize{
#'   \item Filters edges whose start or end vertices fall within the bounding box.
#'   \item Returns a subset of the original graph limited to the specified area.
#' }
#'
#' @return
#' A `data.frame` (or `dodgr` graph) containing only edges within the bounding box.
#'
#' @examples
#' \dontrun{
#' bbox <- sf::st_bbox(c(xmin = 34.7, xmax = 34.8, ymin = 32.0, ymax = 32.1), crs = 4326)
#' subgraph <- constrain_graph(graph, bbox)
#' }
#'
#' @export
constrain_graph <- function(graph, bbox) {

  graph <- graph[
   (graph$.vx0_x >= bbox$xmin &
    graph$.vx0_x <= bbox$xmax &
    graph$.vx0_y >= bbox$ymin &
    graph$.vx0_y <= bbox$ymax) |
   (graph$.vx1_x >= bbox$xmin &
    graph$.vx1_x <= bbox$xmax &
    graph$.vx1_y >= bbox$ymin &
    graph$.vx1_y <= bbox$ymax),]

  return(graph)

}
