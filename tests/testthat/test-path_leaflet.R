testthat::test_that("path_leaflet returns a leaflet object", {
  path <- shortest_path_igraph(
    from_node_ID = 54,
    to_node_ID = 61,
    graph_object = graph,
    unit = "minutes",
    path = TRUE
  )
  map <- path_leaflet(path, graph_object = graph)

  testthat::expect_s3_class(map, "leaflet")
})
