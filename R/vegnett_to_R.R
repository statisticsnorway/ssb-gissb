# -*- coding: utf-8 -*-

#' Convert the Norwegian road network (NVDB Ruteplan nettverksdatasett) into network graphs in R
#'
#' @title Convert road network (`sf`) to igraph, sf/data.frame and cppRouting objects
#' @description The function `vegnett_to_R` can be used to convert the Norwegian
#'   road network, downloaded from \href{https://kartkatalog.geonorge.no/metadata/nvdb-ruteplan-nettverksdatasett/8d0f9066-34f9-4423-be12-8e8523089313}{Geonorge},
#'   into a list of five objects used for network analysis and routing in R
#'   (`graph`, `nodes`, `edges`, `graph_cppRouting_minutes`, and
#'   `graph_cppRouting_meters`).
#'
#' @param vegnett The Norwegian road network as an `sf` object, downloaded from
#'   \href{https://kartkatalog.geonorge.no/metadata/nvdb-ruteplan-nettverksdatasett/8d0f9066-34f9-4423-be12-8e8523089313}{Geonorge}.
#' @param crs_out Numeric EPSG code for the coordinate reference system (CRS) of
#'   the returned `nodes` object. Default is `25833`.
#' @param year Numeric four-digit year of the road network. Due to changes in the
#'   format of the files between 2021 and 2022, the most important thing is to
#'   choose between the "old" format (-2021) or the new format (2022-). Default
#'   is `2022`.
#' @param fromnodeID Character string with the column name for the origin node ID
#'   in `vegnett`. Default is `"FROMNODE"`.
#' @param tonodeID Character string with the column name for the destination node
#'   ID in `vegnett`. Default is `"TONODE"`.
#' @param FT_minutes Character string with the column name for forward drive time
#'   in minutes. Default is `"DRIVETIME_FW"`.
#' @param TF_minutes Character string with the column name for backward drive
#'   time in minutes. Default is `"DRIVETIME_BW"`.
#' @param meters Character string with the column name for road segment length in
#'   meters. Default is `"SHAPE_LENGTH"`.
#' @param turn_restrictions Logical. If `TRUE`, turn restrictions from
#'   `turnrestrictions_geom` in the calling environment are applied. Default is
#'   `FALSE`.
#' @param ferry Logical or numeric. If `TRUE` (default), all edges involving
#'   ferries retain their original drive time. If numeric, specifies the ferry
#'   speed in km/h used to recalculate drive times for ferry links (`ISFERRY == 1`
#'   in 2022+ road networks, or `ROADCLASS == 4` in older networks).
#' @param keep_all_attributes Logical. If `TRUE` (default), retains all original
#'   road network columns in `edges` and `graph` for backward compatibility.
#'   If `FALSE`, keeps only routing-relevant columns (`from`, `to`, `minutes`,
#'   `meters`, `direction`, `edgeID`, `FROMNODEID_new`, `TONODEID_new`,
#'   `geometry`) in `edges` and `graph`, substantially reducing memory usage.
#'
#' @return A list of five elements:
#'   \enumerate{
#'     \item `graph`: A `tbl_graph` / `igraph` object of the road network.
#'     \item `nodes`: An `sf` point object with `nodeID`, `geometry`, and
#'       `membership`.
#'     \item `edges`: A `data.frame` with directed road network edges.
#'     \item `graph_cppRouting_minutes`: A `cppRouting` graph with drive time
#'       (`minutes`) as edge weights.
#'     \item `graph_cppRouting_meters`: A `cppRouting` graph with road length
#'       (`meters`) as edge weights.
#'   }
#'
#' @examples
#' vegnett_list <- vegnett_to_R(
#'   vegnett = vegnett_sampledata,
#'   year = 2021,
#'   fromnodeID = "FROMNODEID",
#'   tonodeID = "TONODEID",
#'   FT_minutes = "FT_MINUTES",
#'   TF_minutes = "TF_MINUTES",
#'   meters = "SHAPE_LENGTH"
#' )
#'
#' graph <- vegnett_list[[1]]
#' nodes <- vegnett_list[[2]]
#' edges <- vegnett_list[[3]]
#' graph_cppRouting_minutes <- vegnett_list[[4]]
#' graph_cppRouting_meters <- vegnett_list[[5]]
#'
#' @encoding UTF-8
#' @export
vegnett_to_R <- function(
    vegnett,
    crs_out = 25833,
    year = 2022,
    fromnodeID = "FROMNODE",
    tonodeID = "TONODE",
    FT_minutes = "DRIVETIME_FW",
    TF_minutes = "DRIVETIME_BW",
    meters = "SHAPE_LENGTH",
    turn_restrictions = FALSE,
    ferry = TRUE,
    keep_all_attributes = TRUE
) {
  orig_geom_col <- attr(vegnett, "sf_column")
  names(vegnett) <- toupper(names(vegnett))
  geom_col_upper <- toupper(orig_geom_col)
  names(vegnett)[names(vegnett) == geom_col_upper] <- "geometry"
  attr(vegnett, "sf_column") <- "geometry"
  orig_crs <- sf::st_crs(vegnett$geometry)
  orig_prec <- sf::st_precision(vegnett$geometry)

  oneway_all <- vegnett$ONEWAY
  ft_min_all <- vegnett[[FT_minutes]]
  tf_min_all <- vegnett[[TF_minutes]]

  keep <- (oneway_all == "TF" & !is.na(tf_min_all) & tf_min_all > 0) |
    (oneway_all == "FT" & !is.na(ft_min_all) & ft_min_all > 0) |
    (oneway_all == "B" & ((!is.na(ft_min_all) & ft_min_all > 0) | (!is.na(tf_min_all) & tf_min_all > 0)))
  keep_idx <- which(keep)

  g_orig <- vegnett$geometry
  g_sub_raw <- unclass(g_orig)[keep_idx]

  bruk_rask_cast <- (
    (inherits(g_orig, "sfc_MULTILINESTRING") && all(lengths(g_sub_raw) == 1L)) ||
      (inherits(g_orig, "sfc_LINESTRING") && !any(sf::st_is_empty(g_orig[keep_idx])))
  )

  if (bruk_rask_cast) {
    raw_list <- if (inherits(g_orig, "sfc_MULTILINESTRING")) {
      unlist(g_sub_raw, recursive = FALSE)
    } else {
      g_sub_raw
    }
    rm(g_sub_raw)

    all_xyz <- unlist(raw_list, use.names = FALSE)
    len_i <- lengths(raw_list)
    ncol_i <- if (length(raw_list) > 0L) ncol(raw_list[[1L]]) else 2L
    k_i <- len_i %/% ncol_i
    end_pos <- cumsum(len_i)
    off_i <- end_pos - len_i
    x_first <- all_xyz[off_i + 1L]
    x_end <- all_xyz[off_i + k_i]
    y_first <- all_xyz[off_i + k_i + 1L]
    y_end <- all_xyz[off_i + 2L * k_i]
    rm(all_xyz, len_i, k_i, end_pos, off_i)

    cls_xy_ls <- c("XY", "LINESTRING", "sfg")
    if (ncol_i > 2L) {
      linestrings <- lapply(raw_list, function(m) {
        res <- m[, 1:2, drop = FALSE]
        class(res) <- cls_xy_ls
        res
      })
    } else {
      linestrings <- lapply(raw_list, `class<-`, cls_xy_ls)
    }
    rm(raw_list)
    g_keep_sfc <- sf::st_sfc(linestrings, crs = orig_crs, precision = orig_prec)
    rm(linestrings)

    veg_no_geom <- unclass(vegnett)
    veg_no_geom$geometry <- NULL
    veg_keep_cols <- lapply(veg_no_geom, `[`, keep_idx)
    rm(veg_no_geom)
  } else {
    suppressWarnings({
      veg_tmp <- sf::st_zm(vegnett[keep_idx, ], drop = TRUE)
      veg_tmp <- sf::st_cast(veg_tmp, "LINESTRING")
    })
    g_keep_sfc <- sf::st_geometry(veg_tmp)
    raw_list <- unclass(g_keep_sfc)
    all_xy <- unlist(raw_list, use.names = FALSE)
    len_i <- lengths(raw_list)
    k_i <- len_i %/% 2L
    end_pos <- cumsum(len_i)
    off_i <- end_pos - len_i
    x_first <- all_xy[off_i + 1L]
    x_end <- all_xy[off_i + k_i]
    y_first <- all_xy[off_i + k_i + 1L]
    y_end <- all_xy[end_pos]
    rm(raw_list, all_xy, len_i, k_i, end_pos, off_i)

    veg_keep_cols <- unclass(sf::st_drop_geometry(veg_tmp))
    rm(veg_tmp)
  }

  orig_col_order <- names(unclass(vegnett))
  if (is.numeric(ferry)) {
    km <- veg_keep_cols[[meters]] / 1000
    ft_new <- (km / ferry) * 60
    er_ferge <- if ("ISFERRY" %in% names(veg_keep_cols)) {
      !is.na(veg_keep_cols$ISFERRY) & veg_keep_cols$ISFERRY == 1
    } else {
      !is.na(veg_keep_cols$ROADCLASS) & veg_keep_cols$ROADCLASS == 4
    }
    veg_keep_cols[[FT_minutes]] <- ifelse(er_ferge, ft_new, veg_keep_cols[[FT_minutes]])
    veg_keep_cols[[TF_minutes]] <- ifelse(er_ferge, ft_new, veg_keep_cols[[TF_minutes]])
    veg_keep_cols$FT_minutes_new <- ft_new
    orig_col_order <- c(orig_col_order, "FT_minutes_new")
  }

  oneway <- veg_keep_cols$ONEWAY
  idx_B <- which(oneway == "B")
  idx_FT <- which(oneway == "FT")
  idx_TF <- which(oneway == "TF")

  n_B <- length(idx_B)
  n_FT <- length(idx_FT)
  n_TF <- length(idx_TF)
  n_fwd <- n_B + n_FT
  n_bwd <- n_B + n_TF
  n_edges <- n_fwd + n_bwd

  row_idx <- c(idx_B, idx_FT, idx_B, idx_TF)
  direction_vec <- c(
    rep("B_FT", n_B),
    rep("FT", n_FT),
    rep("B_TF", n_B),
    rep("TF", n_TF)
  )

  if (!isTRUE(turn_restrictions)) {
    order_unique_roads <- c(idx_B, idx_FT, idx_TF)
    n_roads <- length(order_unique_roads)

    z_first_v <- complex(real = x_first, imaginary = y_first)
    z_end_v <- complex(real = x_end, imaginary = y_end)

    z_roads <- complex(2L * n_roads)
    odd_r <- seq.int(1L, 2L * n_roads, by = 2L)
    even_r <- seq.int(2L, 2L * n_roads, by = 2L)
    z_roads[odd_r] <- z_first_v[order_unique_roads]
    z_roads[even_r] <- z_end_v[order_unique_roads]
    rm(z_first_v, z_end_v)

    unike_z <- unique(z_roads)
    node_id_roads <- match(z_roads, unike_z)
    rm(z_roads)
    node_first_ord <- node_id_roads[odd_r]
    node_end_ord <- node_id_roads[even_r]

    r_B <- seq_len(n_B)
    r_FT <- if (n_FT > 0L) (n_B + 1L):(n_B + n_FT) else integer(0)
    r_TF <- if (n_TF > 0L) (n_B + n_FT + 1L):n_roads else integer(0)

    source_nodes <- c(node_first_ord[r_B], node_first_ord[r_FT], node_end_ord[r_B], node_end_ord[r_TF])
    target_nodes <- c(node_end_ord[r_B], node_end_ord[r_FT], node_first_ord[r_B], node_first_ord[r_TF])

    first_node_pos <- match(seq_along(unike_z), node_id_roads)
    rm(node_id_roads, node_first_ord, node_end_ord)
    first_road_ord_idx <- (first_node_pos + 1L) %/% 2L
    er_odd_first <- (first_node_pos %% 2L) == 1L
    first_veg_keep_idx <- order_unique_roads[first_road_ord_idx]

    node_X <- ifelse(er_odd_first, x_first[first_veg_keep_idx], x_end[first_veg_keep_idx])
    node_Y <- ifelse(er_odd_first, y_first[first_veg_keep_idx], y_end[first_veg_keep_idx])

    edge_id_vec <- seq_len(n_edges)
    er_bwd_vec <- c(rep(FALSE, n_fwd), rep(TRUE, n_bwd))
  } else {
    # Fallback when turn_restrictions == TRUE
    edges_cols_tr <- lapply(veg_keep_cols, `[`, row_idx)
    g_attrs <- attributes(g_keep_sfc)
    g_tr <- unclass(g_keep_sfc)[row_idx]
    attributes(g_tr) <- g_attrs
    edges_cols_tr$geometry <- g_tr
    edges_cols_tr <- edges_cols_tr[orig_col_order]
    edges_cols_tr$direction <- direction_vec
    edges_cols_tr$edgeID <- seq_len(n_edges)

    bwd_range <- if (n_bwd > 0L) (n_fwd + 1L):n_edges else integer(0)
    if (length(bwd_range) > 0L) {
      edges_cols_tr[[FT_minutes]][bwd_range] <- edges_cols_tr[[TF_minutes]][bwd_range]
    }
    from_col_vals <- edges_cols_tr[[fromnodeID]]
    to_col_vals <- edges_cols_tr[[tonodeID]]
    edges_cols_tr$FROMNODEID_new <- from_col_vals
    edges_cols_tr$TONODEID_new <- to_col_vals
    if (length(bwd_range) > 0L) {
      edges_cols_tr$FROMNODEID_new[bwd_range] <- to_col_vals[bwd_range]
      edges_cols_tr$TONODEID_new[bwd_range] <- from_col_vals[bwd_range]
    }
    attr(edges_cols_tr, "row.names") <- .set_row_names(n_edges)
    class(edges_cols_tr) <- "data.frame"
    edges_tr <- sf::st_as_sf(edges_cols_tr, sf_column_name = "geometry")

    if (year <= 2021) {
      tr_e1 <- unique(as.character(turnrestrictions_geom$Edge1FID))
      tr_e2 <- unique(as.character(turnrestrictions_geom$Edge2FID))
      e1_keep <- veg_keep_cols$FID %in% tr_e1
      e2_keep <- veg_keep_cols$FID %in% tr_e2
      vegnett_Edge1FID <- data.frame(
        FID = veg_keep_cols$FID[e1_keep],
        FROMNODEID_1 = veg_keep_cols[[fromnodeID]][e1_keep],
        TONODEID_1 = veg_keep_cols[[tonodeID]][e1_keep],
        stringsAsFactors = FALSE
      )
      vegnett_Edge2FID <- data.frame(
        FID = veg_keep_cols$FID[e2_keep],
        FROMNODEID_2 = veg_keep_cols[[fromnodeID]][e2_keep],
        TONODEID_2 = veg_keep_cols[[tonodeID]][e2_keep],
        stringsAsFactors = FALSE
      )
      turnrestrictions_geom <- turnrestrictions_geom %>%
        dplyr::left_join(vegnett_Edge1FID, by = c(Edge1FID = "FID")) %>%
        dplyr::left_join(vegnett_Edge2FID, by = c(Edge2FID = "FID")) %>%
        dplyr::mutate(
          fromToNode = dplyr::case_when(Edge1End == "N" ~ FROMNODEID_1, Edge1End == "Y" ~ TONODEID_1, TRUE ~ ""),
          toToNode = dplyr::case_when(
            Edge1End == "N" & FROMNODEID_1 == FROMNODEID_2 ~ TONODEID_2,
            Edge1End == "Y" & TONODEID_1 == FROMNODEID_2 ~ TONODEID_2,
            TRUE ~ FROMNODEID_2
          ),
          turn = 1
        ) %>%
        dplyr::select(fromToNode, toToNode, Edge1End, FROMNODEID_1, TONODEID_1, FROMNODEID_2, TONODEID_2)
    }
    turnrestrictions_geom <- turnrestrictions_geom %>%
      dplyr::rename(FROMNODEID = fromToNode, TONODEID = toToNode) %>%
      dplyr::mutate(turn = 1)
    edges_tr <- dplyr::left_join(
      edges_tr,
      turnrestrictions_geom,
      by = c(FROMNODEID_new = "FROMNODEID", TONODEID_new = "TONODEID")
    ) %>%
      dplyr::filter(is.na(turn))

    kept_edges <- edges_tr$edgeID
    row_idx <- row_idx[kept_edges]
    direction_vec <- edges_tr$direction
    edge_id_vec <- kept_edges
    er_bwd_vec <- direction_vec %in% c("B_TF", "TF")

    n_cur_edges <- length(row_idx)
    z_first_v <- complex(real = x_first, imaginary = y_first)
    z_end_v <- complex(real = x_end, imaginary = y_end)
    z_interleaved <- complex(2L * n_cur_edges)
    odd_pos <- seq.int(1L, 2L * n_cur_edges, by = 2L)
    even_pos <- seq.int(2L, 2L * n_cur_edges, by = 2L)
    z_interleaved[odd_pos] <- z_first_v[row_idx]
    z_interleaved[even_pos] <- z_end_v[row_idx]
    unike_z <- unique(z_interleaved)
    node_id_all <- match(z_interleaved, unike_z)
    node_odd <- node_id_all[odd_pos]
    node_even <- node_id_all[even_pos]
    source_nodes <- ifelse(er_bwd_vec, node_even, node_odd)
    target_nodes <- ifelse(er_bwd_vec, node_odd, node_even)

    first_node_pos <- match(seq_along(unike_z), node_id_all)
    first_edge_idx <- (first_node_pos + 1L) %/% 2L
    er_odd_first <- (first_node_pos %% 2L) == 1L
    first_veg_keep_idx <- row_idx[first_edge_idx]
    node_X <- ifelse(er_odd_first, x_first[first_veg_keep_idx], x_end[first_veg_keep_idx])
    node_Y <- ifelse(er_odd_first, y_first[first_veg_keep_idx], y_end[first_veg_keep_idx])
  }

  # Remove self-loops (from == to) before building edges_out and igraph
  non_loop <- source_nodes != target_nodes
  nl_idx <- which(non_loop)
  n_edges_nl <- length(nl_idx)

  row_idx_nl <- row_idx[nl_idx]
  direction_nl <- direction_vec[nl_idx]
  edge_id_nl <- edge_id_vec[nl_idx]
  er_bwd_nl <- er_bwd_vec[nl_idx]
  from_nl <- source_nodes[nl_idx]
  to_nl <- target_nodes[nl_idx]

  g_attrs <- attributes(g_keep_sfc)
  g_nl <- unclass(g_keep_sfc)[row_idx_nl]
  attributes(g_nl) <- g_attrs
  rm(g_keep_sfc)

  if (isTRUE(keep_all_attributes)) {
    edges_cols <- lapply(veg_keep_cols, `[`, row_idx_nl)
    edges_cols$geometry <- g_nl
    edges_cols <- edges_cols[orig_col_order]
    edges_cols$direction <- direction_nl
    edges_cols$edgeID <- edge_id_nl

    if (any(er_bwd_nl)) {
      bwd_nl <- which(er_bwd_nl)
      edges_cols[[FT_minutes]][bwd_nl] <- edges_cols[[TF_minutes]][bwd_nl]
    }
    from_col_vals <- edges_cols[[fromnodeID]]
    to_col_vals <- edges_cols[[tonodeID]]
    edges_cols$FROMNODEID_new <- from_col_vals
    edges_cols$TONODEID_new <- to_col_vals
    if (any(er_bwd_nl)) {
      edges_cols$FROMNODEID_new[bwd_nl] <- to_col_vals[bwd_nl]
      edges_cols$TONODEID_new[bwd_nl] <- from_col_vals[bwd_nl]
    }
    if (isTRUE(turn_restrictions)) {
      edges_cols$turn <- rep(NA_real_, n_edges_nl)
    }
    names(edges_cols)[names(edges_cols) == meters] <- "meters"
    names(edges_cols)[names(edges_cols) == FT_minutes] <- "minutes"
  } else {
    minutes_nl <- veg_keep_cols[[FT_minutes]][row_idx_nl]
    if (any(er_bwd_nl)) {
      bwd_nl <- which(er_bwd_nl)
      minutes_nl[bwd_nl] <- veg_keep_cols[[TF_minutes]][row_idx_nl[bwd_nl]]
    }
    meters_nl <- veg_keep_cols[[meters]][row_idx_nl]
    from_col_vals <- veg_keep_cols[[fromnodeID]][row_idx_nl]
    to_col_vals <- veg_keep_cols[[tonodeID]][row_idx_nl]
    from_new_nl <- from_col_vals
    to_new_nl <- to_col_vals
    if (any(er_bwd_nl)) {
      from_new_nl[bwd_nl] <- to_col_vals[bwd_nl]
      to_new_nl[bwd_nl] <- from_col_vals[bwd_nl]
    }
    edges_cols <- list(
      minutes = minutes_nl,
      meters = meters_nl,
      geometry = g_nl,
      direction = direction_nl,
      edgeID = edge_id_nl,
      FROMNODEID_new = from_new_nl,
      TONODEID_new = to_new_nl
    )
  }

  edges_out <- c(list(from = from_nl, to = to_nl), edges_cols)
  attr(edges_out, "row.names") <- .set_row_names(n_edges_nl)
  class(edges_out) <- "data.frame"
  rm(edges_cols, g_nl)

  gr <- igraph::graph_from_edgelist(cbind(from_nl, to_nl), directed = TRUE)
  if (igraph::gorder(gr) < length(unike_z)) {
    gr <- igraph::add_vertices(gr, length(unike_z) - igraph::gorder(gr))
  }
  membership_vec <- igraph::components(gr)$membership

  nodes_out_df <- data.frame(
    nodeID = seq_along(unike_z),
    membership = membership_vec,
    X = node_X,
    Y = node_Y
  )
  nodes_out <- sf::st_as_sf(nodes_out_df, coords = c("X", "Y"), crs = crs_out)

  if (isTRUE(keep_all_attributes)) {
    v_attrs <- lapply(veg_keep_cols, `[`, first_veg_keep_idx)
    if (!isTRUE(turn_restrictions)) {
      er_tf_first <- first_road_ord_idx > n_fwd
      v_attrs$direction <- ifelse(
        first_road_ord_idx <= n_B, "B_FT",
        ifelse(first_road_ord_idx <= n_fwd, "FT", "TF")
      )
    } else {
      er_tf_first <- er_bwd_vec[first_edge_idx]
      v_attrs$direction <- direction_vec[first_edge_idx]
    }
    if (any(er_tf_first)) {
      tf_pos <- which(er_tf_first)
      v_attrs[[FT_minutes]][tf_pos] <- v_attrs[[TF_minutes]][tf_pos]
    }
    v_from_vals <- v_attrs[[fromnodeID]]
    v_to_vals <- v_attrs[[tonodeID]]
    v_attrs$FROMNODEID_new <- v_from_vals
    v_attrs$TONODEID_new <- v_to_vals
    if (any(er_tf_first)) {
      v_attrs$FROMNODEID_new[tf_pos] <- v_to_vals[tf_pos]
      v_attrs$TONODEID_new[tf_pos] <- v_from_vals[tf_pos]
    }
    if (isTRUE(turn_restrictions)) {
      v_attrs$turn <- rep(NA_real_, length(unike_z))
    }
    v_attrs$nodeID <- seq_along(unike_z)
    v_geom <- nodes_out$geometry
    sf::st_crs(v_geom) <- orig_crs
    v_attrs$geometry <- v_geom
    agr_names <- setdiff(names(v_attrs), "geometry")
    attr(v_attrs, "sf_column") <- "geometry"
    attr(v_attrs, "agr") <- factor(
      rep(NA_character_, length(agr_names)),
      levels = c("constant", "aggregate", "identity")
    )
    names(attr(v_attrs, "agr")) <- agr_names
  } else {
    v_geom <- nodes_out$geometry
    sf::st_crs(v_geom) <- orig_crs
    v_attrs <- list(
      nodeID = seq_along(unike_z),
      membership = membership_vec,
      geometry = v_geom
    )
  }
  rm(veg_keep_cols)

  # Set vertex.attributes before edge.attributes to avoid duplicating 4.2M edge geometries
  igraph::vertex.attributes(gr) <- v_attrs
  igraph::edge.attributes(gr) <- unclass(edges_out)[-c(1L, 2L)]
  graph <- tidygraph::as_tbl_graph(gr)
  rm(gr, v_attrs)

  Nodes_int <- unique(c(from_nl, to_nl))
  Nodes_chr <- as.character(Nodes_int)
  n_nodes_used <- length(Nodes_int)
  id_seq <- 0L:(n_nodes_used - 1L)
  dict <- data.frame(ref = Nodes_chr, id = id_seq, stringsAsFactors = FALSE)

  from_id <- fastmatch::fmatch(from_nl, Nodes_int) - 1L
  to_id <- fastmatch::fmatch(to_nl, Nodes_int) - 1L
  attr(Nodes_int, ".match.hash") <- NULL

  coords_sub <- data.frame(
    nodeID = Nodes_chr,
    X = as.numeric(node_X[Nodes_int]),
    Y = as.numeric(node_Y[Nodes_int]),
    stringsAsFactors = FALSE
  )
  attr(coords_sub, "row.names") <- Nodes_int
  attrib <- list(aux = NULL, cap = NULL, alpha = NULL, beta = NULL)

  graph_cppRouting_minutes <- list(
    data = data.frame(from = from_id, to = to_id, dist = as.numeric(edges_out$minutes), stringsAsFactors = FALSE),
    coords = coords_sub,
    nbnode = n_nodes_used,
    dict = dict,
    attrib = attrib
  )
  graph_cppRouting_meters <- list(
    data = data.frame(from = from_id, to = to_id, dist = as.numeric(edges_out$meters), stringsAsFactors = FALSE),
    coords = coords_sub,
    nbnode = n_nodes_used,
    dict = dict,
    attrib = attrib
  )

  return(list(graph, nodes_out, edges_out, graph_cppRouting_minutes, graph_cppRouting_meters))
}

# globalVariables
utils::globalVariables(c(
  "graph", "nodes", "edges", "ONEWAY", "km", "hours", ":=", "km_h",
  "FT_minutes_new", "FID", "fromToNode", "toToNode",
  "FROMNODEID_1", "TONODEID_1", "FROMNODEID_2", "TONODEID_2",
  "turn", "L1", "edgeID", ".", "xy", "geometry",
  "Edge1End", "start_end", "nodeID", "from", "to", "minutes",
  "X", "Y", "to_node", "coords_google", "variabel", "from_node",
  "graph_cppRouting_minutes", "from_nodeID",
  "coords_google_1", "coords_google_2", "lat", "turnrestrictions_geom"
))

# Suppress R CMD check note
#' @importFrom here here
#' @importFrom sf st_geometry
NULL
