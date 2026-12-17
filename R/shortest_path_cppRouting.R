# -*- coding: utf-8 -*-

#' Shortest path (cppRouting)
#'
#' @title Calculate shortest path in minutes or meters using cppRouting
#' @description The function `shortest_path_cppRouting` calculates the
#'   shortest path (either in minutes or meters) between one or more `from` and
#'   `to` nodes in the Norwegian road network using
#'   `cppRouting::get_distance_matrix(..., algorithm = "phast")`.
#'   Before the function can be used, the road network must be converted to a
#'   `cppRouting` object called `graph_cppRouting_minutes` or
#'   `graph_cppRouting_meters` (or supplied via `graph_cppRouting_object`).
#'   This can be done with the function [GISSB::vegnett_to_R()].
#'
#' @param from_node_ID Numeric or integer vector with one or more from node IDs.
#' @param to_node_ID Numeric or integer vector with one or more to node IDs.
#' @param unit Character string with `"minutes"` to calculate the shortest path
#'   in minutes or `"meters"` for the shortest path in meters. Default is
#'   `"minutes"`.
#' @param dist Character string that specifies if all shortest paths between all
#'   supplied from and to nodes are returned (`"all"`), or if only the minimum
#'   (`"min"`) or maximum (`"max"`) value for each from node ID is returned.
#'   Default is `"all"`.
#' @param graph_cppRouting_object The road network structured as a `cppRouting`
#'   graph object. This can be created with the function [GISSB::vegnett_to_R()].
#'
#' @return A `data.frame` (or `tibble`) with `from_nodeID`, `to_nodeID`, and the
#'   distance in `minutes` or `meters`.
#'
#' @examples
#' shortest_path_cppRouting(
#'   from_node_ID = 25,
#'   to_node_ID = 33,
#'   unit = "minutes",
#'   graph_cppRouting_object = graph_cppRouting_minutes_sampledata
#' )
#'
#' shortest_path_cppRouting(
#'   from_node_ID = 25,
#'   to_node_ID = 33,
#'   unit = "meters",
#'   graph_cppRouting_object = graph_cppRouting_meters_sampledata
#' )
#'
#' shortest_path_cppRouting(
#'   from_node_ID = 25,
#'   to_node_ID = c(32, 33),
#'   unit = "minutes",
#'   dist = "min",
#'   graph_cppRouting_object = graph_cppRouting_minutes_sampledata
#' )
#'
#' @encoding UTF-8
#' @export
shortest_path_cppRouting <- function(
    from_node_ID,
    to_node_ID,
    unit = "minutes",
    dist = "all",
    graph_cppRouting_object = graph_cppRouting_minutes
) {
  dists <- cppRouting::get_distance_matrix(
    graph_cppRouting_object,
    from = from_node_ID,
    to = to_node_ID,
    algorithm = "phast"
  )

  rn_chr <- rownames(dists)
  cn_chr <- colnames(dists)
  rn <- as.integer(rn_chr)
  cn <- as.integer(cn_chr)

  if (dist %in% c("min", "max")) {
    er_gyldig_rad <- rowSums(!is.na(dists)) > 0L
    if (!any(er_gyldig_rad)) {
      tom_df <- tibble::tibble(
        from_nodeID = integer(0),
        to_nodeID = integer(0),
        !!rlang::sym(unit) := numeric(0)
      )
      return(tom_df)
    }

    mat <- dists[er_gyldig_rad, , drop = FALSE]
    rn_sub <- rn[er_gyldig_rad]
    rn_chr_sub <- rn_chr[er_gyldig_rad]

    mat_sok <- mat
    if (dist == "min") {
      mat_sok[is.na(mat_sok)] <- Inf
      best_col <- max.col(-mat_sok, ties.method = "first")
    } else {
      mat_sok[is.na(mat_sok)] <- -Inf
      best_col <- max.col(mat_sok, ties.method = "first")
    }

    best_val <- mat[cbind(seq_len(nrow(mat)), best_col)]
    ord <- order(rn_chr_sub)

    res <- tibble::tibble(
      from_nodeID = rn_sub[ord],
      to_nodeID = cn[best_col[ord]],
      !!rlang::sym(unit) := as.numeric(best_val[ord])
    )
    return(res)
  }

  # dist == "all"
  n_from <- nrow(dists)
  n_to <- ncol(dists)
  res <- data.frame(
    from_nodeID = rep(rn, times = n_to),
    to_nodeID = rep(cn, each = n_from),
    stringsAsFactors = FALSE
  )
  res[[unit]] <- as.numeric(as.vector(dists))
  return(res)
}
