#' Add access zones to a routing network
#'
#' Adds point locations, such as metro stations, to an existing routing
#' network by connecting each point to network edges within a specified
#' maximum distance.
#'
#' The `buffer_distance` is used only as a maximum search distance. For each
#' eligible network edge, the access point is placed at the location on the
#' edge that is closest to the station. This avoids unnecessary detours caused
#' by placing access nodes at the boundary of a buffer.
#'
#' If the access point falls in the interior of an edge, the original edge is
#' split into two edges. A connector edge is then added between the access
#' point and the station.
#'
#' @param points An `sf` object containing POINT geometries for the locations
#'   to add to the network.
#' @param nodes An `sf` object, or a data frame containing an `sfc` geometry
#'   column, containing network nodes.
#' @param edges An `sf` object, or a data frame containing an `sfc` geometry
#'   column, containing network edges.
#' @param ID_col Name of the ID column in `points`.
#' @param buffer_distance Maximum distance in metres from a point to a network
#'   edge that may be considered a valid access.
#' @param crs Projected coordinate reference system.
#' @param node_id_col Name of the node ID column.
#' @param edge_id_col Name of the edge ID column.
#' @param from_col Name of the edge origin-node column.
#' @param to_col Name of the edge destination-node column.
#' @param distance_col Name of the edge-length column used for routing.
#' @param connector_weight How the routing cost of access connectors should be
#'   calculated. `"distance"` uses the actual straight-line distance between
#'   the access point and the station. `"zero"` treats reaching the access
#'   point as reaching the station.
#' @param endpoint_tolerance Distance in metres within which an access point
#'   is considered identical to an existing edge endpoint.
#'
#' @return A named list containing `nodes`, `edges`, `access_nodes`,
#'   `station_nodes`, and `unmatched_points`.
#'
#' @export
add_access_zones_to_network <- function(
    points,
    nodes,
    edges,
    ID_col,
    buffer_distance = 30,
    crs = 25833,
    node_id_col = "nodeID",
    edge_id_col = "edgeID",
    from_col = "from",
    to_col = "to",
    distance_col = "meters",
    connector_weight = c("distance", "zero"),
    endpoint_tolerance = 0.05) {

  connector_weight <- match.arg(connector_weight)


  # Helper: restore sf class --------------------------------------------

  restore_sf <- function(x, object_name) {

    if (inherits(x, "sf")) {
      return(x)
    }

    geometry_columns <- names(x)[
      vapply(
        x,
        inherits,
        logical(1),
        what = "sfc"
      )
    ]

    if (length(geometry_columns) != 1) {
      stop(
        object_name,
        " must be an sf object or contain exactly one sfc geometry column."
      )
    }

    x <- sf::st_as_sf(
      x,
      sf_column_name = geometry_columns
    )

    if (is.na(sf::st_crs(x))) {
      x <- sf::st_set_crs(
        x,
        crs
      )
    }

    return(x)
  }


  # Checks ---------------------------------------------------------------

  if (!inherits(points, "sf")) {
    stop("points must be an sf object.")
  }

  nodes <- restore_sf(
    nodes,
    "nodes"
  )

  edges <- restore_sf(
    edges,
    "edges"
  )

  if (!requireNamespace("lwgeom", quietly = TRUE)) {
    stop(
      "Package 'lwgeom' is required to split network edges."
    )
  }


  # Required columns -----------------------------------------------------

  missing_point_cols <- setdiff(
    ID_col,
    names(points)
  )

  missing_node_cols <- setdiff(
    node_id_col,
    names(nodes)
  )

  missing_edge_cols <- setdiff(
    c(
      edge_id_col,
      from_col,
      to_col,
      distance_col
    ),
    names(edges)
  )

  if (length(missing_point_cols) > 0) {
    stop(
      "Missing column(s) in points: ",
      paste(
        missing_point_cols,
        collapse = ", "
      ),
      "."
    )
  }

  if (length(missing_node_cols) > 0) {
    stop(
      "Missing column(s) in nodes: ",
      paste(
        missing_node_cols,
        collapse = ", "
      ),
      "."
    )
  }

  if (length(missing_edge_cols) > 0) {
    stop(
      "Missing column(s) in edges: ",
      paste(
        missing_edge_cols,
        collapse = ", "
      ),
      "."
    )
  }


  # CRS ------------------------------------------------------------------

  points <- sf::st_transform(
    points,
    crs = crs
  )

  nodes <- sf::st_transform(
    nodes,
    crs = crs
  )

  edges <- sf::st_transform(
    edges,
    crs = crs
  )


  # Geometry checks ------------------------------------------------------

  point_geometry_types <- unique(
    as.character(
      sf::st_geometry_type(points)
    )
  )

  if (!all(point_geometry_types == "POINT")) {
    stop(
      "points must contain POINT geometries only."
    )
  }

  node_geometry_types <- unique(
    as.character(
      sf::st_geometry_type(nodes)
    )
  )

  if (!all(node_geometry_types == "POINT")) {
    stop(
      "nodes must contain POINT geometries only."
    )
  }

  edge_geometry_types <- unique(
    as.character(
      sf::st_geometry_type(edges)
    )
  )

  if (!all(
    edge_geometry_types %in%
    c("LINESTRING", "MULTILINESTRING")
  )) {
    stop(
      "edges must contain LINESTRING or MULTILINESTRING geometries only."
    )
  }


  # Convert MULTILINESTRING to LINESTRING if necessary ------------------

  if (any(
    sf::st_geometry_type(edges) == "MULTILINESTRING"
  )) {

    warning(
      "MULTILINESTRING geometries were found. ",
      "Casting these to LINESTRING may repeat edge attributes."
    )

    edges <- sf::st_cast(
      edges,
      "LINESTRING",
      do_split = TRUE
    )
  }


  # Validate IDs ---------------------------------------------------------

  if (anyNA(nodes[[node_id_col]])) {
    stop(
      "Node IDs contain missing values."
    )
  }

  if (anyDuplicated(nodes[[node_id_col]]) > 0) {
    stop(
      "Node IDs must be unique."
    )
  }

  if (anyNA(edges[[edge_id_col]])) {
    stop(
      "Edge IDs contain missing values."
    )
  }

  if (anyDuplicated(edges[[edge_id_col]]) > 0) {
    stop(
      "Edge IDs must be unique."
    )
  }


  # Check that every edge endpoint exists -------------------------------

  edge_node_ids <- unique(
    c(
      as.character(edges[[from_col]]),
      as.character(edges[[to_col]])
    )
  )

  node_ids <- as.character(
    nodes[[node_id_col]]
  )

  missing_edge_nodes <- setdiff(
    edge_node_ids,
    node_ids
  )

  if (length(missing_edge_nodes) > 0) {

    missing_text <- paste(
      utils::head(
        missing_edge_nodes,
        20
      ),
      collapse = ", "
    )

    if (length(missing_edge_nodes) > 20) {
      missing_text <- paste0(
        missing_text,
        ", ..."
      )
    }

    stop(
      "Some edges refer to node IDs that do not exist in nodes. ",
      "Missing node IDs: ",
      missing_text,
      "."
    )
  }


  # Metadata columns -----------------------------------------------------

  if (!"node_type" %in% names(nodes)) {
    nodes$node_type <- "network"
  }

  if (!"station_id" %in% names(nodes)) {
    nodes$station_id <- NA_character_
  }

  if (!"edge_type" %in% names(edges)) {
    edges$edge_type <- "network"
  }

  if (!"station_id" %in% names(edges)) {
    edges$station_id <- NA_character_
  }

  if (!"access_distance" %in% names(edges)) {
    edges$access_distance <- NA_real_
  }


  # ID counters ----------------------------------------------------------

  node_ids_numeric <- suppressWarnings(
    as.integer(
      nodes[[node_id_col]]
    )
  )

  edge_ids_numeric <- suppressWarnings(
    as.integer(
      edges[[edge_id_col]]
    )
  )

  if (anyNA(node_ids_numeric)) {
    stop(
      "node IDs must be numeric for this function."
    )
  }

  if (anyNA(edge_ids_numeric)) {
    stop(
      "edge IDs must be numeric for this function."
    )
  }

  next_node_id <- max(
    node_ids_numeric,
    na.rm = TRUE
  ) + 1L

  next_edge_id <- max(
    edge_ids_numeric,
    na.rm = TRUE
  ) + 1L


  # Objects used for return values --------------------------------------

  access_nodes_list <- list()
  station_nodes_list <- list()

  unmatched_rows <- integer()

  access_counter <- 0L
  station_counter <- 0L


  # Loop over stations ---------------------------------------------------

  for (point_i in seq_len(nrow(points))) {

    station <- points[
      point_i,
      ,
      drop = FALSE
    ]

    station_id <- as.character(
      station[[ID_col]][1]
    )

    message(
      "Processing station: ",
      station_id
    )


    # Ordinary network edges only ---------------------------------------

    network_edge_rows <- which(
      edges$edge_type == "network"
    )

    if (length(network_edge_rows) == 0) {

      unmatched_rows <- c(
        unmatched_rows,
        point_i
      )

      next
    }

    network_edges <- edges[
      network_edge_rows,
      ,
      drop = FALSE
    ]


    # Find edges within maximum search distance -------------------------

    candidate_relative_rows <- sf::st_is_within_distance(
      station,
      network_edges,
      dist = buffer_distance
    )[[1]]

    if (length(candidate_relative_rows) == 0) {

      unmatched_rows <- c(
        unmatched_rows,
        point_i
      )

      next
    }

    candidate_edge_rows <- network_edge_rows[
      candidate_relative_rows
    ]

    candidate_edge_ids <- unique(
      edges[[edge_id_col]][candidate_edge_rows]
    )


    # Add station node ---------------------------------------------------

    station_node_id <- next_node_id

    next_node_id <- next_node_id + 1L

    station_node_df <- data.frame(
      nodeID_internal = station_node_id,
      node_type = "station",
      station_id = station_id
    )

    names(station_node_df)[1] <- node_id_col

    station_node <- sf::st_sf(
      station_node_df,
      geometry = sf::st_geometry(
        station
      )
    )

    nodes <- dplyr::bind_rows(
      nodes,
      station_node
    )


    # Keep track of connectors for this station -------------------------

    n_connectors <- 0L

    station_access_node_ids <- integer()


    # Loop over candidate edges -----------------------------------------

    for (candidate_edge_id in candidate_edge_ids) {

      edge_row_number <- which(
        as.character(edges[[edge_id_col]]) ==
          as.character(candidate_edge_id) &
          edges$edge_type == "network"
      )

      if (length(edge_row_number) != 1) {
        next
      }

      edge <- edges[
        edge_row_number,
        ,
        drop = FALSE
      ]


      # Closest point on edge to station --------------------------------

      nearest_line <- sf::st_nearest_points(
        sf::st_geometry(station),
        sf::st_geometry(edge)
      )

      nearest_coordinates <- sf::st_coordinates(
        nearest_line
      )

      if (nrow(nearest_coordinates) < 2) {
        next
      }

      access_coordinates <- nearest_coordinates[
        nrow(nearest_coordinates),
        c("X", "Y")
      ]

      access_point <- sf::st_sfc(
        sf::st_point(
          as.numeric(
            access_coordinates
          )
        ),
        crs = sf::st_crs(edges)
      )

      access_distance <- as.numeric(
        sf::st_distance(
          sf::st_geometry(station),
          access_point
        )
      )

      if (
        length(access_distance) != 1 ||
        is.na(access_distance) ||
        access_distance > buffer_distance
      ) {
        next
      }


      # Existing endpoints of candidate edge ----------------------------

      from_node_id <- edge[[from_col]][1]
      to_node_id <- edge[[to_col]][1]

      from_node_row <- which(
        as.character(nodes[[node_id_col]]) ==
          as.character(from_node_id)
      )

      to_node_row <- which(
        as.character(nodes[[node_id_col]]) ==
          as.character(to_node_id)
      )

      if (
        length(from_node_row) != 1 ||
        length(to_node_row) != 1
      ) {
        next
      }

      from_geometry <- sf::st_geometry(
        nodes[
          from_node_row,
          ,
          drop = FALSE
        ]
      )

      to_geometry <- sf::st_geometry(
        nodes[
          to_node_row,
          ,
          drop = FALSE
        ]
      )

      distance_to_from <- as.numeric(
        sf::st_distance(
          access_point,
          from_geometry
        )
      )

      distance_to_to <- as.numeric(
        sf::st_distance(
          access_point,
          to_geometry
        )
      )


      # Reuse existing endpoint if sufficiently close -------------------

      if (distance_to_from <= endpoint_tolerance) {

        access_node_id <- as.integer(
          from_node_id
        )

        access_point <- from_geometry

      } else if (distance_to_to <= endpoint_tolerance) {

        access_node_id <- as.integer(
          to_node_id
        )

        access_point <- to_geometry

      } else {

        # Split original edge -------------------------------------------

        split_geometry <- lwgeom::st_split(
          sf::st_geometry(edge),
          access_point
        )

        split_parts <- sf::st_collection_extract(
          split_geometry,
          "LINESTRING"
        )

        if (length(split_parts) != 2) {

          warning(
            "Could not split edge ",
            candidate_edge_id,
            " for station ",
            station_id,
            "."
          )

          next
        }


        # Create new access node ----------------------------------------

        access_node_id <- next_node_id

        next_node_id <- next_node_id + 1L

        access_node_df <- data.frame(
          nodeID_internal = access_node_id,
          node_type = "access",
          station_id = NA_character_
        )

        names(access_node_df)[1] <- node_id_col

        access_node <- sf::st_sf(
          access_node_df,
          geometry = access_point
        )

        nodes <- dplyr::bind_rows(
          nodes,
          access_node
        )


        # Determine which split segment belongs to original from-node ---

        distance_parts_from <- as.numeric(
          sf::st_distance(
            split_parts,
            from_geometry
          )
        )

        part_from <- which.min(
          distance_parts_from
        )

        part_to <- setdiff(
          seq_along(split_parts),
          part_from
        )

        if (length(part_to) != 1) {
          next
        }


        # First split edge ----------------------------------------------

        edge_part_1 <- edge

        edge_part_1[[edge_id_col]] <- next_edge_id

        next_edge_id <- next_edge_id + 1L

        edge_part_1[[from_col]] <- from_node_id
        edge_part_1[[to_col]] <- access_node_id

        edge_part_1 <- sf::st_set_geometry(
          edge_part_1,
          split_parts[part_from]
        )

        edge_part_1[[distance_col]] <- as.numeric(
          sf::st_length(
            edge_part_1
          )
        )


        # Second split edge ---------------------------------------------

        edge_part_2 <- edge

        edge_part_2[[edge_id_col]] <- next_edge_id

        next_edge_id <- next_edge_id + 1L

        edge_part_2[[from_col]] <- access_node_id
        edge_part_2[[to_col]] <- to_node_id

        edge_part_2 <- sf::st_set_geometry(
          edge_part_2,
          split_parts[part_to]
        )

        edge_part_2[[distance_col]] <- as.numeric(
          sf::st_length(
            edge_part_2
          )
        )


        # Replace original edge by the two split edges ------------------

        edges <- edges[
          -edge_row_number,
          ,
          drop = FALSE
        ]

        edges <- dplyr::bind_rows(
          edges,
          edge_part_1,
          edge_part_2
        )
      }


      # Avoid duplicate connector from same network node ----------------

      if (access_node_id %in% station_access_node_ids) {
        next
      }

      station_access_node_ids <- c(
        station_access_node_ids,
        access_node_id
      )


      # Recalculate distance after potential endpoint snapping ----------

      access_distance <- as.numeric(
        sf::st_distance(
          sf::st_geometry(station),
          access_point
        )
      )


      # Connector geometry ----------------------------------------------

      access_xy <- sf::st_coordinates(
        access_point
      )[1, c("X", "Y")]

      station_xy <- sf::st_coordinates(
        station
      )[1, c("X", "Y")]

      connector_geometry <- sf::st_sfc(
        sf::st_linestring(
          rbind(
            access_xy,
            station_xy
          )
        ),
        crs = sf::st_crs(edges)
      )


      # Connector routing weight ----------------------------------------

      if (connector_weight == "zero") {

        connector_meters <- 0

      } else {

        connector_meters <- access_distance
      }


      # Add connector edge ----------------------------------------------

      connector_df <- data.frame(
        edgeID_internal = next_edge_id,
        from_internal = access_node_id,
        to_internal = station_node_id,
        meters_internal = connector_meters,
        edge_type = "station_access",
        station_id = station_id,
        access_distance = access_distance
      )

      names(connector_df)[
        names(connector_df) == "edgeID_internal"
      ] <- edge_id_col

      names(connector_df)[
        names(connector_df) == "from_internal"
      ] <- from_col

      names(connector_df)[
        names(connector_df) == "to_internal"
      ] <- to_col

      names(connector_df)[
        names(connector_df) == "meters_internal"
      ] <- distance_col

      connector <- sf::st_sf(
        connector_df,
        geometry = connector_geometry
      )

      edges <- dplyr::bind_rows(
        edges,
        connector
      )

      next_edge_id <- next_edge_id + 1L

      n_connectors <- n_connectors + 1L


      # Store access-node information -----------------------------------

      access_counter <- access_counter + 1L

      access_node_info <- data.frame(
        nodeID_internal = access_node_id,
        station_id = station_id,
        access_distance = access_distance,
        source_edge_id = as.character(
          candidate_edge_id
        )
      )

      names(access_node_info)[1] <- node_id_col

      access_nodes_list[[access_counter]] <- sf::st_sf(
        access_node_info,
        geometry = access_point
      )
    }


    # Remove station node if no connector was created -------------------

    if (n_connectors == 0) {

      nodes <- nodes |>
        dplyr::filter(
          as.character(.data[[node_id_col]]) !=
            as.character(station_node_id)
        )

      unmatched_rows <- c(
        unmatched_rows,
        point_i
      )

    } else {

      station_counter <- station_counter + 1L

      station_nodes_list[[station_counter]] <- station_node
    }
  }


  # Combine access nodes -------------------------------------------------

  if (length(access_nodes_list) > 0) {

    access_nodes <- dplyr::bind_rows(
      access_nodes_list
    )

  } else {

    access_nodes_df <- data.frame(
      nodeID_internal = integer(),
      station_id = character(),
      access_distance = numeric(),
      source_edge_id = character()
    )

    names(access_nodes_df)[1] <- node_id_col

    access_nodes <- sf::st_sf(
      access_nodes_df,
      geometry = sf::st_sfc(
        crs = sf::st_crs(nodes)
      )
    )
  }


  # Combine station nodes ------------------------------------------------

  if (length(station_nodes_list) > 0) {

    station_nodes <- dplyr::bind_rows(
      station_nodes_list
    )

  } else {

    station_nodes <- nodes[
      0,
      ,
      drop = FALSE
    ]
  }


  # Unmatched points -----------------------------------------------------

  unmatched_rows <- unique(
    unmatched_rows
  )

  unmatched_points <- points[
    unmatched_rows,
    ,
    drop = FALSE
  ]

  if (nrow(unmatched_points) > 0) {

    warning(
      nrow(unmatched_points),
      " point(s) could not be connected to the network."
    )
  }


  # Return ---------------------------------------------------------------

  return(
    list(
      nodes = nodes,
      edges = edges,
      access_nodes = access_nodes,
      station_nodes = station_nodes,
      unmatched_points = unmatched_points
    )
  )
}
