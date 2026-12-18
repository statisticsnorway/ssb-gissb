testthat::test_that("coords_to_node works for direction from and to, knn > 1, and catches POINT EMPTY", {
  test_coords <- nodes_sampledata[c(5, 10, 15), ] %>%
    dplyr::mutate(adresse_id = c("A1", "A2", "A3"))

  from_res <- coords_to_node(
    coords = test_coords,
    nodes_object = nodes_sampledata,
    edges_object = edges_sampledata,
    direction = "from",
    ID_col = "adresse_id",
    knn = 3
  )

  testthat::expect_s3_class(from_res, "data.frame")
  testthat::expect_equal(nrow(from_res), 9L)
  testthat::expect_equal(from_res$knn_from_node, rep(1:3, each = 3))
  testthat::expect_equal(from_res$adresse_id, rep(c("A1", "A2", "A3"), times = 3))
  testthat::expect_true(all(c("from_nodeID", "membership_from_node", "coords_google_from_node", "dist_coord_node_from") %in% names(from_res)))

  to_res <- coords_to_node(
    coords = test_coords,
    nodes_object = nodes_sampledata,
    edges_object = edges_sampledata,
    direction = "to",
    ID_col = "adresse_id",
    knn = 2
  )

  testthat::expect_s3_class(to_res, "data.frame")
  testthat::expect_equal(nrow(to_res), 6L)
  testthat::expect_equal(to_res$knn_to_node, rep(1:2, each = 3))
  testthat::expect_equal(to_res$adresse_id, rep(c("A1", "A2", "A3"), times = 2))
  testthat::expect_true(all(c("to_nodeID", "membership_to_node", "coords_google_to_node", "dist_coord_node_to") %in% names(to_res)))

  tom_coord <- sf::st_sf(
    adresse_id = c("A1", "A_TOM"),
    geometry = sf::st_sfc(
      sf::st_geometry(test_coords)[[1]],
      sf::st_point(),
      crs = sf::st_crs(test_coords)
    )
  )
  testthat::expect_error(
    coords_to_node(
      coords = tom_coord,
      nodes_object = nodes_sampledata,
      edges_object = edges_sampledata,
      direction = "from",
      ID_col = "adresse_id"
    ),
    "POINT EMPTY"
  )

  testthat::expect_null(suppressMessages(coords_to_node(NULL)))
})
