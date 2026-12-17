# -*- coding: utf-8 -*-

#' Visualize the shortest path with Leaflet
#'
#' @title Plot shortest path route on an interactive Leaflet map
#' @description The function `path_leaflet` visualizes the shortest path (in
#'   minutes or meters) calculated with [GISSB::shortest_path_igraph()] (where
#'   `path = TRUE`). Internet connection is required to load the background tiles.
#'
#' @param path Output (`list`) from `shortest_path_igraph(..., path = TRUE)`.
#' @param graph_object A `tbl_graph` or `igraph` object representing the road
#'   network, created by [GISSB::vegnett_to_R()].
#'
#' @return A `leaflet` htmlwidget map object showing the shortest path between
#'   the chosen from and to node in the road network.
#'
#' @examples
#' shortest_path_igraph(
#'   from_node_ID = 25,
#'   to_node_ID = 33,
#'   unit = "minutes",
#'   path = TRUE,
#'   graph_object = graph_sampledata
#' ) %>%
#'   path_leaflet(graph_object = graph_sampledata)
#'
#' @encoding UTF-8
#' @export
path_leaflet <- function(
    path,
    graph_object = graph
) {
  graph_object <- suppressMessages(igraph::upgrade_graph(graph_object))
  eids <- as.integer(unlist(path$epath))
  geom_sub <- igraph::edge_attr(graph_object, "geometry")[eids]
  route_sf <- sf::st_as_sf(data.frame(id = seq_along(eids)), geometry = geom_sub) %>%
    sf::st_transform(4326)

  leaflet_out <- route_sf %>%
    leaflet::leaflet() %>%
    leaflet::addPolylines() %>%
    leaflet::addTiles()
  return(leaflet_out)
}
