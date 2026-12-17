testthat::test_that("coords_to_google formats coordinates and preserves CRS", {
  utvalg_nodes <- nodes_sampledata[1:25, ]
  g_ny <- coords_to_google(utvalg_nodes)

  testthat::expect_s3_class(g_ny, "sf")
  testthat::expect_true("coords_google" %in% names(g_ny))
  testthat::expect_equal(nrow(g_ny), 25L)
  testthat::expect_equal(sf::st_crs(g_ny)$epsg, 25833L)
  testthat::expect_true(all(grepl("^[0-9]+\\.[0-9]+, [0-9]+\\.[0-9]+$", g_ny$coords_google)))

  # Handles NULL input gracefully (e.g. when piped from address_to_coords() offline)
  testthat::expect_null(suppressMessages(coords_to_google(NULL)))
})
