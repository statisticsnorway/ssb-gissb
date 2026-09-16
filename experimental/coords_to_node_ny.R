
#' Match coordinates to nodes in a network
#'
#' Matches point coordinates to the nearest node or nodes in a network using
#' k-nearest-neighbour search. The search can be restricted to nodes occurring
#' as origin nodes, destination nodes, or include all nodes in the network.
#'
#' Optionally, the search can also be restricted to one or more network
#' components using the node membership variable.
#'
#' @param coords An `sf` object containing point geometries to be matched to
#'   network nodes.
#'
#' @param nodes_object An `sf` object containing the network nodes. The object
#'   must contain the columns `nodeID` and `membership`.
#'
#' @param edges_object A data frame containing the network edges. The object
#'   must contain the columns `from` and `to`, identifying the node IDs at each
#'   end of an edge.
#'
#' @param direction Character string specifying which nodes should be included
#'   in the nearest-neighbour search. One of:
#'
#'   * `"from"`: search among nodes occurring in `edges_object$from`.
#'   * `"to"`: search among nodes occurring in `edges_object$to`.
#'   * `"both"`: search among all nodes in `nodes_object`.
#'
#' @param ID_col Character string giving the name of the identifier column in
#'   `coords`. The identifier is included in the returned object.
#'
#' @param crs_out Coordinate reference system used for the distance calculation.
#'   The value is passed to [sf::st_transform()]. A projected coordinate
#'   reference system should normally be used so that Euclidean distances have
#'   a meaningful linear unit. Default is EPSG:25833.
#'
#' @param knn Positive integer specifying the number of nearest nodes to return
#'   for each input point. Default is `1`.
#'
#' @param membership Logical. If `TRUE`, the candidate nodes are restricted to
#'   the network components specified by `membership_values`. Default is
#'   `FALSE`.
#'
#' @param membership_values A vector containing the membership values of the
#'   network components that should be included in the search. Required when
#'   `membership = TRUE`. Ignored when `membership = FALSE`.
#'
#' @return A data frame with one row for each matched point-node combination.
#'   If `knn > 1`, each input point is represented by `knn` rows.
#'
#'   The returned columns depend on `direction`.
#'
#'   For `direction = "from"`, the result includes:
#'
#'   * `from_nodeID`: ID of the matched node.
#'   * `coords_google_from_node`: node coordinates transformed for use with
#'     Google-based map services.
#'   * `membership_from_node`: network component membership of the matched node.
#'   * `knn_from_node`: nearest-neighbour rank.
#'   * `dist_coord_node_from`: distance between the input point and the matched
#'     node.
#'
#'   For `direction = "to"`, corresponding columns with the suffix
#'   `_to_node` or `_to` are returned.
#'
#'   For `direction = "both"`, the result includes:
#'
#'   * `nodeID`: ID of the matched node.
#'   * `coords_google_node`: node coordinates transformed for use with
#'     Google-based map services.
#'   * `membership_node`: network component membership of the matched node.
#'   * `knn_node`: nearest-neighbour rank.
#'   * `dist_coord_node`: distance between the input point and the matched node.
#'
#'   The identifier column specified by `ID_col` is also included.
#'
#' @details
#' The function first determines the set of candidate nodes according to
#' `direction`. For `"from"` and `"to"`, only nodes that occur in the
#' corresponding edge column are included. For `"both"`, all nodes are eligible.
#'
#' If `membership = TRUE`, candidate nodes are further restricted to nodes whose
#' `membership` value occurs in `membership_values`.
#'
#' Both the input coordinates and candidate nodes are transformed to `crs_out`
#' before the nearest-neighbour search is performed using [nabor::knn()].
#' Consequently, the distances returned by the function are expressed in the
#' coordinate units of `crs_out`.
#'
#' The geometries in `coords` and `nodes_object` should represent points. The
#' coordinate reference systems of both objects must be defined so that they can
#' be transformed using [sf::st_transform()].
#'
#' @examples
#' \dontrun{
#' # Match each point to the nearest node occurring as an origin node
#' from_node <- coords_to_node(
#'   coords = origins,
#'   nodes_object = nodes,
#'   edges_object = edges,
#'   direction = "from"
#' )
#'
#' # Return the three nearest nodes
#' nearest_nodes <- coords_to_node(
#'   coords = locations,
#'   nodes_object = nodes,
#'   edges_object = edges,
#'   direction = "both",
#'   knn = 3
#' )
#'
#' # Restrict the search to the network component of previously matched nodes
#' to_node <- coords_to_node(
#'   coords = destinations,
#'   nodes_object = nodes,
#'   edges_object = edges,
#'   direction = "to"
#' )
#'
#' from_node <- coords_to_node(
#'   coords = origins,
#'   nodes_object = nodes,
#'   edges_object = edges,
#'   direction = "from",
#'   membership = TRUE,
#'   membership_values = to_node$membership_to_node
#' )
#' }
#'
#' @export

coords_to_node <- function(coords,
                           nodes_object = nodes,
                           edges_object = edges,
                           direction = c("from", "to", "both"),
                           ID_col = "ID",
                           crs_out = 25833,
                           knn = 1,
                           membership = FALSE,
                           membership_values = NULL) {

  direction <- match.arg(direction)

  nodes <- nodes_object
  edges <- edges_object

  # Sjekk argumenter -------------------------------------------------------

  if (!ID_col %in% colnames(coords)) {
    stop(
      "Kolonnen '", ID_col, "' finnes ikke i coords."
    )
  }

  if (!is.numeric(knn) || length(knn) != 1 || knn < 1 || knn %% 1 != 0) {
    stop("knn må være et positivt heltall.")
  }

  if (!is.logical(membership) || length(membership) != 1) {
    stop("membership må være TRUE eller FALSE.")
  }

  if (membership && is.null(membership_values)) {
    stop(
      "Når membership = TRUE må membership_values oppgis."
    )
  }

  # Velg noder -------------------------------------------------------------

  nodes_search <- switch(
    direction,

    "from" = nodes |>
      dplyr::filter(.data$nodeID %in% unique(edges$from)),

    "to" = nodes |>
      dplyr::filter(.data$nodeID %in% unique(edges$to)),

    "both" = nodes
  )

  # Begrens til valgte nettverkskomponenter -------------------------------

  if (membership) {

    nodes_search <- nodes_search |>
      dplyr::filter(
        .data$membership %in% unique(membership_values)
      )
  }

  if (nrow(nodes_search) == 0) {
    stop("Ingen noder er tilgjengelige etter filtrering.")
  }

  if (knn > nrow(nodes_search)) {
    stop(
      "knn kan ikke være større enn antall tilgjengelige noder (",
      nrow(nodes_search),
      ")."
    )
  }

  # Transformer til CRS brukt for avstandsberegning -----------------------

  nodes_search_crs <- sf::st_transform(
    nodes_search,
    crs = crs_out
  )

  coords_crs <- sf::st_transform(
    coords,
    crs = crs_out
  )

  # Lag koordinatmatriser --------------------------------------------------

  node_coords <- sf::st_coordinates(nodes_search_crs)
  query_coords <- sf::st_coordinates(coords_crs)

  node_coords <- node_coords[, c("X", "Y"), drop = FALSE]
  query_coords <- query_coords[, c("X", "Y"), drop = FALSE]

  # Finn nærmeste noder ----------------------------------------------------

  node_index <- nabor::knn(
    data = node_coords,
    query = query_coords,
    k = knn
  )

  # Informasjon om nodene --------------------------------------------------

  nodes_output <- nodes_search |>
    sf::st_transform(crs = 4326) |>
    coords_to_google() |>
    data.frame() |>
    dplyr::select(-geometry)

  # nabor returnerer matriser med én kolonne per nabo.
  # as.vector() leser kolonnevis:
  # alle første naboer, deretter alle andre naboer osv.

  node_idx <- as.vector(node_index$nn.idx)
  dists <- as.vector(node_index$nn.dists)

  result <- nodes_output[node_idx, , drop = FALSE]

  # ID fra input -----------------------------------------------------------

  result[[ID_col]] <- rep(
    coords[[ID_col]],
    times = knn
  )

  # Nummer på nærmeste nabo ------------------------------------------------

  neighbour_number <- rep(
    seq_len(knn),
    each = nrow(coords)
  )

  # Navn på resultatkolonner ----------------------------------------------

  if (direction == "from") {

    result <- result |>
      dplyr::rename(
        from_nodeID = nodeID,
        coords_google_from_node = coords_google,
        membership_from_node = membership
      )

    result$knn_from_node <- neighbour_number
    result$dist_coord_node_from <- dists

  } else if (direction == "to") {

    result <- result |>
      dplyr::rename(
        to_nodeID = nodeID,
        coords_google_to_node = coords_google,
        membership_to_node = membership
      )

    result$knn_to_node <- neighbour_number
    result$dist_coord_node_to <- dists

  } else {

    result <- result |>
      dplyr::rename(
        coords_google_node = coords_google,
        membership_node = membership
      )

    result$knn_node <- neighbour_number
    result$dist_coord_node <- dists
  }

  rownames(result) <- NULL

  return(result)
}
