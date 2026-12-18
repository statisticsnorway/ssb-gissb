# -*- coding: utf-8 -*-

#' Connect coordinates to the nearest nodes in the road network
#'
#' @title Find the nearest nodes in the road network for given coordinates
#' @description The function `coords_to_node` finds the `knn` nearest nodes
#'   in the Norwegian road network (in meters) for supplied coordinates.
#'
#' @param coords An `sf` object with the coordinates that should be connected
#'   to the road network.
#' @param nodes_object An `sf` object with the nodes of the road network. This
#'   can be created with the function [GISSB::vegnett_to_R()].
#' @param edges_object A `data.frame` with the edges of the road network. This
#'   can be created with the function [GISSB::vegnett_to_R()].
#' @param direction Character string with `"from"` if the points should be from
#'   nodes or `"to"` if the points should be to nodes. Default is `"from"`.
#' @param ID_col Character string with the name of the ID column in `coords`.
#'   Default is `"ID"`.
#' @param crs_out Numeric EPSG code for the coordinate reference system (CRS).
#'   Default is `25833`.
#' @param knn Integer specifying the number of nearest nodes to return for each
#'   coordinate. Default is `1`.
#' @param membership Logical. If `TRUE`, the search for nodes is limited to
#'   nodes that belong to a road network component connected to the `to_node` or
#'   `from_node` object in the calling environment. Default is `FALSE`.
#'
#' @details Before the function can be used, the nodes of the road network must
#'   be converted to an `sf` object called `nodes` (or supplied via
#'   `nodes_object`). This can be done with the function [GISSB::vegnett_to_R()].
#'
#' @return A `data.frame` with the columns `from_nodeID`/`to_nodeID`,
#'   `membership_from_node`/`membership_to_node`,
#'   `coords_google_from_node`/`coords_google_to_node`,
#'   `knn_from_node`/`knn_to_node`, the column specified in `ID_col`, and
#'   `dist_coord_node_from`/`dist_coord_node_to`.
#'
#' @examples
#' sample_coords <- nodes_sampledata[1:3, ]
#' sample_coords$ID <- 1:3
#' coords_to_node(
#'   coords = sample_coords,
#'   direction = "from",
#'   nodes_object = nodes_sampledata,
#'   edges_object = edges_sampledata
#' )
#'
#' \donttest{
#' coords <- address_to_coords(zip_code = "0185", address = "Schweigaards gate 10")
#' if (!is.null(coords)) {
#'   coords_to_node(
#'     coords = coords,
#'     direction = "from",
#'     nodes_object = nodes_sampledata,
#'     edges_object = edges_sampledata
#'   )
#' }
#' }
#'
#' @encoding UTF-8
#' @export
coords_to_node <- function(
    coords,
    nodes_object = nodes,
    edges_object = edges,
    direction = "from",
    ID_col = "ID",
    crs_out = 25833,
    knn = 1,
    membership = FALSE
) {
  if (is.null(coords)) {
    message("`coords` is NULL. Returning NULL.")
    return(invisible(NULL))
  }
  nodes <- nodes_object
  edges <- edges_object

  if (direction == "from") {
    nodes_start <- nodes[fastmatch::fmatch(nodes$nodeID, edges$from, nomatch = 0L) > 0L, ]
    if (membership == TRUE) {
      nodes_start <- nodes_start %>%
        dplyr::filter(membership %in% unique(to_node$membership_to_node))
    }

    coords_start <- sf::st_coordinates(nodes_start)
    from_coord <- matrix(sf::st_coordinates(coords), ncol = 2)
    colnames(from_coord) <- c("X", "Y")
    if (anyNA(from_coord)) {
      stop("`coords` contains empty geometries or NA coordinates (`POINT EMPTY`). Filter out missing coordinates before calling `coords_to_node()`.")
    }

    node_index_o <- nabor::knn(data = coords_start, query = from_coord, k = knn)

    idx_vec <- as.vector(node_index_o$nn.idx)
    unike_idx <- unique(idx_vec)
    nodes_unike <- coords_to_google(nodes_start[unike_idx, ], crs_out = 4326)
    nodes_unike_df <- data.frame(
      from_nodeID = nodes_unike$nodeID,
      membership_from_node = nodes_unike$membership,
      coords_google_from_node = nodes_unike$coords_google,
      stringsAsFactors = FALSE
    )

    pos <- fastmatch::fmatch(idx_vec, unike_idx)
    start_node <- nodes_unike_df[pos, , drop = FALSE]
    start_node$knn_from_node <- rep(seq_len(knn), each = nrow(coords))

    id_vals <- sf::st_drop_geometry(coords)[[ID_col]]
    start_node[[ID_col]] <- rep(id_vals, times = knn)
    start_node$dist_coord_node_from <- as.vector(node_index_o$nn.dists)
    rownames(start_node) <- NULL
    return(start_node)
  }

  if (direction == "to") {
    nodes_end <- nodes[fastmatch::fmatch(nodes$nodeID, edges$to, nomatch = 0L) > 0L, ]
    if (membership == TRUE) {
      nodes_end <- nodes_end %>%
        dplyr::filter(membership %in% unique(from_node$membership_from_node))
    }

    coords_end <- sf::st_coordinates(nodes_end)
    to_coord <- matrix(sf::st_coordinates(coords), ncol = 2)
    colnames(to_coord) <- c("X", "Y")
    if (anyNA(to_coord)) {
      stop("`coords` contains empty geometries or NA coordinates (`POINT EMPTY`). Filter out missing coordinates before calling `coords_to_node()`.")
    }

    node_index_d <- nabor::knn(data = coords_end, query = to_coord, k = knn)

    idx_vec <- as.vector(node_index_d$nn.idx)
    unike_idx <- unique(idx_vec)
    nodes_unike <- coords_to_google(nodes_end[unike_idx, ], crs_out = 4326)
    nodes_unike_df <- data.frame(
      to_nodeID = nodes_unike$nodeID,
      membership_to_node = nodes_unike$membership,
      coords_google_to_node = nodes_unike$coords_google,
      stringsAsFactors = FALSE
    )

    pos <- fastmatch::fmatch(idx_vec, unike_idx)
    end_node <- nodes_unike_df[pos, , drop = FALSE]
    end_node$knn_to_node <- rep(seq_len(knn), each = nrow(coords))

    id_vals <- sf::st_drop_geometry(coords)[[ID_col]]
    end_node[[ID_col]] <- rep(id_vals, times = knn)
    end_node$dist_coord_node_to <- as.vector(node_index_d$nn.dists)
    rownames(end_node) <- NULL
    return(end_node)
  }
}
