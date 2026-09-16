#' Add points to a network by splitting the nearest edge
#'
#' Projects each input point onto the nearest network edge. If the projected
#' point does not already coincide with an existing node, the nearest edge is
#' split at the projected point and a new node is inserted.
#'
#' @param points An `sf` object containing POINT geometries.
#' @param nodes An `sf` object, or a data frame containing an `sfc` geometry
#'   column, with network nodes as POINT geometries.
#' @param edges An `sf` object, or a data frame containing an `sfc` geometry
#'   column, with network edges as LINESTRING geometries.
#' @param ID_col Character string naming the identifier column in `points`.
#' @param max_distance Maximum allowed distance from a point to its nearest
#'   edge, in the units of `crs`.
#' @param crs Projected coordinate reference system used for distance
#'   calculations. Default is EPSG:25833.
#' @param node_id_col Name of the node ID column in `nodes`.
#' @param edge_id_col Name of the edge ID column in `edges`.
#' @param from_col Name of the edge origin-node column.
#' @param to_col Name of the edge destination-node column.
#' @param distance_col Name of the edge-length column.
#' @param tolerance Distance tolerance used to determine whether a projected
#'   point coincides with an existing node or edge endpoint.
#' @param warn_outside Logical. If `TRUE`, issue a warning for points farther
#'   than `max_distance` from the network.
#'
#' @return A named list containing `nodes`, `edges`, and `point_nodes`.
#'
#' @export
add_points_to_network <- function(
    points,
    nodes,
    edges,
    ID_col,
    max_distance = 30,
    crs = 25833,
    node_id_col = "nodeID",
    edge_id_col = "edgeID",
    from_col = "from",
    to_col = "to",
    distance_col = "meters",
    tolerance = 0.01,
    warn_outside = TRUE) {

  # Konverter til sf ved behov --------------------------------------------

  as_sf_if_needed <- function(x, object_name) {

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

    if (length(geometry_columns) == 0) {
      stop(
        object_name,
        " must be an sf object or contain an sfc geometry column."
      )
    }

    if (length(geometry_columns) > 1) {
      stop(
        object_name,
        " contains more than one sfc geometry column."
      )
    }

    sf::st_as_sf(
      x,
      sf_column_name = geometry_columns[[1]]
    )
  }


  # Bevar ID-type ----------------------------------------------------------

  cast_id <- function(value, template) {

    if (is.character(template)) {
      return(as.character(value))
    }

    if (is.integer(template)) {
      return(as.integer(value))
    }

    as.numeric(value)
  }


  # Finn projeksjonen av et punkt på en LINESTRING ------------------------

  project_point_to_line <- function(line, point) {

    line_coords <- sf::st_coordinates(
      sf::st_geometry(line)
    )

    line_coords <- line_coords[
      ,
      c("X", "Y"),
      drop = FALSE
    ]

    point_coords <- sf::st_coordinates(
      sf::st_geometry(point)
    )

    point_coords <- point_coords[
      1,
      c("X", "Y")
    ]

    if (nrow(line_coords) < 2) {
      stop("A LINESTRING must contain at least two coordinates.")
    }

    segment_start <- line_coords[
      seq_len(nrow(line_coords) - 1),
      ,
      drop = FALSE
    ]

    segment_end <- line_coords[
      2:nrow(line_coords),
      ,
      drop = FALSE
    ]

    segment_vector <- segment_end - segment_start

    segment_length_squared <- rowSums(
      segment_vector^2
    )

    valid_segments <- segment_length_squared > 0

    if (!any(valid_segments)) {
      stop("The LINESTRING contains no segments with positive length.")
    }

    point_matrix <- matrix(
      point_coords,
      nrow = nrow(segment_start),
      ncol = 2,
      byrow = TRUE
    )

    point_vector <- point_matrix - segment_start

    segment_position <- rep(
      NA_real_,
      nrow(segment_start)
    )

    segment_position[valid_segments] <-
      rowSums(
        point_vector[valid_segments, , drop = FALSE] *
          segment_vector[valid_segments, , drop = FALSE]
      ) /
      segment_length_squared[valid_segments]

    segment_position <- pmax(
      0,
      pmin(
        1,
        segment_position
      )
    )

    projected_coords <- segment_start +
      segment_vector * segment_position

    squared_distance <- rowSums(
      (
        projected_coords -
          point_matrix
      )^2
    )

    squared_distance[!valid_segments] <- Inf

    segment_index <- which.min(
      squared_distance
    )

    snapped_coords <- projected_coords[
      segment_index,
      ,
      drop = FALSE
    ]

    snapped_geometry <- sf::st_sfc(
      sf::st_point(
        as.numeric(snapped_coords[1, ])
      ),
      crs = sf::st_crs(line)
    )


    # Avstand til endepunktene på hele LINESTRING-en

    distance_to_start <- sqrt(
      sum(
        (
          snapped_coords[1, ] -
            line_coords[1, ]
        )^2
      )
    )

    distance_to_end <- sqrt(
      sum(
        (
          snapped_coords[1, ] -
            line_coords[nrow(line_coords), ]
        )^2
      )
    )


    # Dersom projeksjonen ligger på start-/sluttpunktet

    if (distance_to_start <= tolerance) {

      return(
        list(
          location = "start",
          geometry = snapped_geometry,
          segments = NULL
        )
      )
    }

    if (distance_to_end <= tolerance) {

      return(
        list(
          location = "end",
          geometry = snapped_geometry,
          segments = NULL
        )
      )
    }


    # Del koordinatrekken ved projeksjonspunktet --------------------------

    coords_before <- line_coords[
      seq_len(segment_index),
      ,
      drop = FALSE
    ]

    coords_after <- line_coords[
      (segment_index + 1):nrow(line_coords),
      ,
      drop = FALSE
    ]


    # Legg projeksjonspunktet til slutten av første del dersom nødvendig

    if (
      sqrt(
        sum(
          (
            coords_before[nrow(coords_before), ] -
            snapped_coords[1, ]
          )^2
        )
      ) > tolerance
    ) {

      coords_before <- rbind(
        coords_before,
        snapped_coords
      )
    }


    # Legg projeksjonspunktet til starten av andre del dersom nødvendig

    if (
      sqrt(
        sum(
          (
            coords_after[1, ] -
            snapped_coords[1, ]
          )^2
        )
      ) > tolerance
    ) {

      coords_after <- rbind(
        snapped_coords,
        coords_after
      )
    }


    if (
      nrow(coords_before) < 2 ||
      nrow(coords_after) < 2
    ) {
      stop(
        "Could not create two valid LINESTRING segments."
      )
    }


    segments <- sf::st_sfc(
      sf::st_linestring(
        as.matrix(coords_before)
      ),
      sf::st_linestring(
        as.matrix(coords_after)
      ),
      crs = sf::st_crs(line)
    )

    list(
      location = "inside",
      geometry = snapped_geometry,
      segments = segments
    )
  }


  # Opprett ny node --------------------------------------------------------

  create_node <- function(
    node_id,
    geometry,
    template_nodes) {

    new_node <- template_nodes[
      1,
      ,
      drop = FALSE
    ]

    geometry_col <- attr(
      new_node,
      "sf_column"
    )

    non_geometry_cols <- setdiff(
      names(new_node),
      geometry_col
    )

    for (col in non_geometry_cols) {
      new_node[[col]] <- NA
    }

    new_node[[node_id_col]] <- cast_id(
      node_id,
      template_nodes[[node_id_col]]
    )

    sf::st_geometry(new_node) <- geometry

    new_node
  }


  # Konverter objekter -----------------------------------------------------

  points <- as_sf_if_needed(
    points,
    "points"
  )

  nodes <- as_sf_if_needed(
    nodes,
    "nodes"
  )

  edges <- as_sf_if_needed(
    edges,
    "edges"
  )


  # Kontroller kolonner ----------------------------------------------------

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
      paste(missing_point_cols, collapse = ", "),
      "."
    )
  }

  if (length(missing_node_cols) > 0) {
    stop(
      "Missing column(s) in nodes: ",
      paste(missing_node_cols, collapse = ", "),
      "."
    )
  }

  if (length(missing_edge_cols) > 0) {
    stop(
      "Missing column(s) in edges: ",
      paste(missing_edge_cols, collapse = ", "),
      "."
    )
  }


  # Transformer CRS -------------------------------------------------------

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


  # Kontroller geometrityper ----------------------------------------------

  point_types <- unique(
    as.character(
      sf::st_geometry_type(points)
    )
  )

  node_types <- unique(
    as.character(
      sf::st_geometry_type(nodes)
    )
  )

  edge_types <- unique(
    as.character(
      sf::st_geometry_type(edges)
    )
  )

  if (!all(point_types == "POINT")) {
    stop(
      "All geometries in points must be POINT geometries."
    )
  }

  if (!all(node_types == "POINT")) {
    stop(
      "All geometries in nodes must be POINT geometries."
    )
  }

  if (!all(edge_types == "LINESTRING")) {
    stop(
      "All geometries in edges must be LINESTRING geometries. ",
      "Geometry types found: ",
      paste(edge_types, collapse = ", "),
      "."
    )
  }


  # Finn neste node- og edge-ID -------------------------------------------

  node_ids_numeric <- suppressWarnings(
    as.numeric(
      as.character(
        nodes[[node_id_col]]
      )
    )
  )

  edge_ids_numeric <- suppressWarnings(
    as.numeric(
      as.character(
        edges[[edge_id_col]]
      )
    )
  )

  if (any(is.na(node_ids_numeric))) {
    stop(
      "nodeID values must be convertible to numeric values."
    )
  }

  if (any(is.na(edge_ids_numeric))) {
    stop(
      "edgeID values must be convertible to numeric values."
    )
  }

  next_node_id <- max(
    node_ids_numeric,
    na.rm = TRUE
  )

  next_edge_id <- max(
    edge_ids_numeric,
    na.rm = TRUE
  )


  # Resultater -------------------------------------------------------------

  point_node_rows <- vector(
    "list",
    nrow(points)
  )


  # Behandle hvert punkt ---------------------------------------------------

  for (point_index in seq_len(nrow(points))) {

    point <- points[
      point_index,
      ,
      drop = FALSE
    ]

    point_id <- point[[ID_col]][1]


    # Finn nærmeste edge

    nearest_edge_index <- sf::st_nearest_feature(
      point,
      edges
    )

    nearest_edge <- edges[
      nearest_edge_index,
      ,
      drop = FALSE
    ]

    point_edge_distance <- as.numeric(
      sf::st_distance(
        point,
        nearest_edge,
        by_element = TRUE
      )
    )


    # For langt fra nettverket

    if (point_edge_distance > max_distance) {

      if (warn_outside) {
        warning(
          "Point '",
          point_id,
          "' is ",
          round(point_edge_distance, 1),
          " units from the nearest edge and exceeds max_distance = ",
          max_distance,
          "."
        )
      }

      point_node_rows[[point_index]] <- data.frame(
        point_id = point_id,
        nodeID = NA,
        dist_point_node = point_edge_distance,
        original_edgeID = nearest_edge[[edge_id_col]][1],
        new_node = FALSE
      )

      next
    }


    old_from <- nearest_edge[[from_col]][1]
    old_to <- nearest_edge[[to_col]][1]


    # Projiser punktet på edgen

    projection <- project_point_to_line(
      line = nearest_edge,
      point = point
    )

    snapped_point <- sf::st_sf(
      geometry = projection$geometry
    )


    # Hvis projeksjonen ligger på startpunktet -----------------------------

    if (projection$location == "start") {

      point_node_rows[[point_index]] <- data.frame(
        point_id = point_id,
        nodeID = old_from,
        dist_point_node = point_edge_distance,
        original_edgeID = nearest_edge[[edge_id_col]][1],
        new_node = FALSE
      )

      next
    }


    # Hvis projeksjonen ligger på sluttpunktet -----------------------------

    if (projection$location == "end") {

      point_node_rows[[point_index]] <- data.frame(
        point_id = point_id,
        nodeID = old_to,
        dist_point_node = point_edge_distance,
        original_edgeID = nearest_edge[[edge_id_col]][1],
        new_node = FALSE
      )

      next
    }


    # Sjekk om det allerede finnes en node her -----------------------------

    nearest_node_index <- sf::st_nearest_feature(
      snapped_point,
      nodes
    )

    nearest_node_distance <- as.numeric(
      sf::st_distance(
        snapped_point,
        nodes[
          nearest_node_index,
          ,
          drop = FALSE
        ],
        by_element = TRUE
      )
    )

    if (nearest_node_distance <= tolerance) {

      matched_node_id <- nodes[[node_id_col]][
        nearest_node_index
      ]

      point_node_rows[[point_index]] <- data.frame(
        point_id = point_id,
        nodeID = matched_node_id,
        dist_point_node = point_edge_distance,
        original_edgeID = nearest_edge[[edge_id_col]][1],
        new_node = FALSE
      )

      next
    }


    # Opprett ny node ------------------------------------------------------

    next_node_id <- next_node_id + 1

    new_node_id <- cast_id(
      next_node_id,
      nodes[[node_id_col]]
    )

    new_node <- create_node(
      node_id = next_node_id,
      geometry = projection$geometry,
      template_nodes = nodes
    )

    nodes <- dplyr::bind_rows(
      nodes,
      new_node
    )


    # Lag to nye edges -----------------------------------------------------

    new_edges <- nearest_edge[
      rep(1, 2),
      ,
      drop = FALSE
    ]

    next_edge_id <- next_edge_id + 1
    first_edge_id <- next_edge_id

    next_edge_id <- next_edge_id + 1
    second_edge_id <- next_edge_id

    new_edges[[edge_id_col]] <- c(
      cast_id(
        first_edge_id,
        edges[[edge_id_col]]
      ),
      cast_id(
        second_edge_id,
        edges[[edge_id_col]]
      )
    )

    new_edges[[from_col]] <- c(
      old_from,
      new_node_id
    )

    new_edges[[to_col]] <- c(
      new_node_id,
      old_to
    )

    sf::st_geometry(new_edges) <- projection$segments

    new_edges[[distance_col]] <- as.numeric(
      sf::st_length(
        new_edges
      )
    )


    # Erstatt gammel edge med de to nye -----------------------------------

    edges <- edges[
      -nearest_edge_index,
      ,
      drop = FALSE
    ]

    edges <- dplyr::bind_rows(
      edges,
      new_edges
    )


    # Registrer koblingen --------------------------------------------------

    point_node_rows[[point_index]] <- data.frame(
      point_id = point_id,
      nodeID = new_node_id,
      dist_point_node = point_edge_distance,
      original_edgeID = nearest_edge[[edge_id_col]][1],
      new_node = TRUE
    )
  }


  # Samle resultat ---------------------------------------------------------

  point_nodes <- dplyr::bind_rows(
    point_node_rows
  )

  names(point_nodes)[
    names(point_nodes) == "point_id"
  ] <- ID_col

  names(point_nodes)[
    names(point_nodes) == "nodeID"
  ] <- node_id_col


  return(
    list(
      nodes = nodes,
      edges = edges,
      point_nodes = point_nodes
    )
  )
}
