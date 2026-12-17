# -*- coding: utf-8 -*-

#' Shortest path (igraph)
#'
#' @title Calculate shortest path or extract route geometry with igraph
#' @description The function `shortest_path_igraph` calculates the shortest
#'   path (either in minutes or meters) between a `from_node_ID` and
#'   `to_node_ID` in an `igraph` / `tbl_graph` road network object. The function
#'   can also return the node and edge links that the shortest path consists of.
#'   Before the function can be used, the road network must be converted to a
#'   `tbl_graph` object with [GISSB::vegnett_to_R()].
#'
#' @param from_node_ID Numeric or integer origin node ID (if multiple node IDs
#'   are to be used, see [GISSB::shortest_path_cppRouting()]).
#' @param to_node_ID Numeric or integer destination node ID (if multiple node IDs
#'   are to be used, see [GISSB::shortest_path_cppRouting()]).
#' @param graph_object A `tbl_graph` or `igraph` object representing the road
#'   network, created by [GISSB::vegnett_to_R()].
#' @param unit Character string with `"minutes"` or `"meters"`. Default is
#'   `"minutes"`.
#' @param path Logical. If `TRUE`, returns the `igraph::shortest_paths()` result
#'   object (for use with [GISSB::path_leaflet()]). If `FALSE` (default), returns
#'   a one-row `tibble` with the total `length` along the shortest path.
#'
#' @return If `path = FALSE`, a `tibble` with column `length`. If `path = TRUE`,
#'   the list returned by `igraph::shortest_paths()`.
#'
#' @examples
#' shortest_path_igraph(
#'   from_node_ID = 25,
#'   to_node_ID = 33,
#'   unit = "minutes",
#'   graph_object = graph_sampledata
#' )
#'
#' shortest_path_igraph(
#'   from_node_ID = 25,
#'   to_node_ID = 33,
#'   unit = "meters",
#'   graph_object = graph_sampledata
#' )
#'
#' shortest_path_igraph(
#'   from_node_ID = 25,
#'   to_node_ID = 33,
#'   unit = "minutes",
#'   path = TRUE,
#'   graph_object = graph_sampledata
#' )
#'
#' @encoding UTF-8
#' @export
shortest_path_igraph <- function(
    from_node_ID,
    to_node_ID,
    graph_object = graph,
    unit = "minutes",
    path = FALSE
) {
  graph_object <- suppressMessages(igraph::upgrade_graph(graph_object))
  unit_vals <- igraph::edge_attr(graph_object, unit)
  path_graph <- igraph::shortest_paths(
    graph = graph_object,
    from = from_node_ID,
    to = to_node_ID,
    output = "both",
    weights = as.numeric(unit_vals)
  )

  if (isTRUE(path)) {
    return(path_graph)
  }

  eids <- as.integer(unlist(path_graph$epath))
  distance <- tibble::tibble(length = sum(unit_vals[eids]))
  return(distance)
}
