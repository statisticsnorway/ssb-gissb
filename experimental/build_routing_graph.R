#' Build tidygraph and cppRouting objects from network nodes and edges
#'
#' @param nodes An `sf` object containing POINT geometries and a node ID column.
#' @param edges An `sf` object containing network edges.
#' @param crs Projected coordinate reference system used for node coordinates.
#' @param directed Logical. Should the routing graph be directed?
#' @param keep_largest_component Logical. If `TRUE`, retain only the largest
#'   connected component before creating the final routing objects.
#' @param node_id_col Name of the node ID column.
#' @param from_col Name of the edge origin-node column.
#' @param to_col Name of the edge destination-node column.
#' @param distance_col Name of the edge-length column.
#'
#' @return A named list containing `nodes`, `edges`, `graph`,
#'   `graph_cppRouting_meters`, and `node_id_map`.
build_routing_graph <- function(nodes,
                                edges,
                                crs = 25833,
                                directed = FALSE,
                                keep_largest_component = TRUE,
                                node_id_col = "nodeID",
                                from_col = "from",
                                to_col = "to",
                                distance_col = "meters") {

  # Checks ---------------------------------------------------------------

  if (!inherits(nodes, "sf")) {
    stop("nodes must be an sf object.")
  }

  if (!inherits(edges, "sf")) {
    stop("edges must be an sf object.")
  }

  required_node_cols <- node_id_col

  required_edge_cols <- c(
    from_col,
    to_col,
    distance_col
  )

  missing_node_cols <- setdiff(
    required_node_cols,
    names(nodes)
  )

  missing_edge_cols <- setdiff(
    required_edge_cols,
    names(edges)
  )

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

  # Check node IDs -------------------------------------------------------

  if (anyNA(nodes[[node_id_col]])) {
    stop("Node IDs contain missing values.")
  }

  if (anyDuplicated(nodes[[node_id_col]]) > 0) {
    stop("Node IDs must be unique.")
  }


  # CRS ------------------------------------------------------------------

  nodes <- sf::st_transform(
    nodes,
    crs = crs
  )

  edges <- sf::st_transform(
    edges,
    crs = crs
  )


  # Remove self-loops -----------------------------------------------------

  edges <- edges |>
    dplyr::filter(
      as.character(.data[[from_col]]) !=
        as.character(.data[[to_col]])
    )


  # Check that all edge endpoints exist ----------------------------------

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
    stop(
      "Some edge endpoints are missing from nodes. Missing node IDs: ",
      paste(head(missing_edge_nodes, 20), collapse = ", "),
      if (length(missing_edge_nodes) > 20) " ..." else "",
      "."
    )
  }


  # Internal graph builder -----------------------------------------------
  #
  # IMPORTANT:
  # tidygraph interprets integer from/to values as row indices.
  # Therefore node IDs and edge endpoints are converted to character
  # temporarily so that node_key is used for matching.

  make_graph <- function(nodes_input, edges_input) {

    nodes_graph <- nodes_input |>
      tibble::as_tibble()

    edges_graph <- edges_input |>
      tibble::as_tibble()

    nodes_graph[[node_id_col]] <- as.character(
      nodes_graph[[node_id_col]]
    )

    edges_graph[[from_col]] <- as.character(
      edges_graph[[from_col]]
    )

    edges_graph[[to_col]] <- as.character(
      edges_graph[[to_col]]
    )

    tidygraph::tbl_graph(
      nodes = nodes_graph,
      edges = edges_graph,
      directed = directed,
      node_key = node_id_col
    )
  }


  # Initial graph ---------------------------------------------------------

  graph_initial <- make_graph(
    nodes_input = nodes,
    edges_input = edges
  )


  # Connected components -------------------------------------------------

  membership <- igraph::components(
    graph_initial
  )$membership

  nodes$membership <- as.integer(
    membership
  )


  # Keep largest component -----------------------------------------------

  if (keep_largest_component) {

    largest_component <- nodes |>
      sf::st_drop_geometry() |>
      dplyr::count(
        .data$membership,
        sort = TRUE
      ) |>
      dplyr::slice_head(n = 1) |>
      dplyr::pull("membership")

    keep_node_ids <- nodes |>
      sf::st_drop_geometry() |>
      dplyr::filter(
        .data$membership == largest_component
      ) |>
      dplyr::pull(
        dplyr::all_of(node_id_col)
      )

    nodes <- nodes |>
      dplyr::filter(
        as.character(.data[[node_id_col]]) %in%
          as.character(keep_node_ids)
      )

    edges <- edges |>
      dplyr::filter(
        as.character(.data[[from_col]]) %in%
          as.character(keep_node_ids),
        as.character(.data[[to_col]]) %in%
          as.character(keep_node_ids)
      )
  }


  # Renumber nodes --------------------------------------------------------
  #
  # This is important for compatibility with GISSB::shortest_path_igraph().
  # nodeID must correspond to the internal igraph vertex number.

  old_node_ids <- as.character(
    nodes[[node_id_col]]
  )

  new_node_ids <- seq_len(
    nrow(nodes)
  )

  node_id_map <- data.frame(
    old_nodeID = old_node_ids,
    nodeID = new_node_ids
  )

  names(node_id_map)[2] <- node_id_col

  node_lookup <- stats::setNames(
    new_node_ids,
    old_node_ids
  )


  # Update edge node IDs --------------------------------------------------

  edges[[from_col]] <- unname(
    node_lookup[
      as.character(edges[[from_col]])
    ]
  )

  edges[[to_col]] <- unname(
    node_lookup[
      as.character(edges[[to_col]])
    ]
  )

  edges[[from_col]] <- as.integer(
    edges[[from_col]]
  )

  edges[[to_col]] <- as.integer(
    edges[[to_col]]
  )


  # Update node IDs -------------------------------------------------------

  nodes[[node_id_col]] <- as.integer(
    new_node_ids
  )


  # Build final graph -----------------------------------------------------

  graph <- make_graph(
    nodes_input = nodes,
    edges_input = edges
  )


  # Recalculate component membership -------------------------------------

  nodes$membership <- as.integer(
    igraph::components(
      graph
    )$membership
  )

  graph <- make_graph(
    nodes_input = nodes,
    edges_input = edges
  )


  # cppRouting ------------------------------------------------------------

  edges_meters <- edges |>
    sf::st_drop_geometry() |>
    dplyr::select(
      dplyr::all_of(
        c(
          from_col,
          to_col,
          distance_col
        )
      )
    )

  names(edges_meters)[
    names(edges_meters) == distance_col
  ] <- "weight"


  # Node coordinates ------------------------------------------------------

  node_coordinates <- sf::st_coordinates(
    nodes
  )

  node_list_coord <- data.frame(
    nodeID = nodes[[node_id_col]],
    X = node_coordinates[, "X"],
    Y = node_coordinates[, "Y"]
  )

  names(node_list_coord)[1] <- node_id_col


  # Build cppRouting graph ------------------------------------------------

  graph_cppRouting_meters <- cppRouting::makegraph(
    edges_meters,
    directed = directed,
    coords = node_list_coord
  )


  # Return ---------------------------------------------------------------

  list(
    nodes = nodes,
    edges = edges,
    graph = graph,
    graph_cppRouting_meters = graph_cppRouting_meters,
    node_id_map = node_id_map
  )
}
