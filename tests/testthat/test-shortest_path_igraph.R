testthat::test_that("shortest_path_igraph calculates shortest path in minutes, meters, and returns path", {
  distance_min <- shortest_path_igraph(
    from_node_ID = 54,
    to_node_ID = 61,
    graph_object = graph,
    unit = "minutes"
  )
  testthat::expect_s3_class(distance_min, "tbl_df")
  testthat::expect_true(distance_min$length > 0)

  distance_meter <- shortest_path_igraph(
    from_node_ID = 54,
    to_node_ID = 61,
    graph_object = graph,
    unit = "meters"
  )
  testthat::expect_s3_class(distance_meter, "tbl_df")
  testthat::expect_true(distance_meter$length > 0)

  path <- shortest_path_igraph(
    from_node_ID = 54,
    to_node_ID = 61,
    graph_object = graph,
    unit = "minutes",
    path = TRUE
  )
  testthat::expect_type(path, "list")
  testthat::expect_true(length(unlist(path$epath)) > 0)
})
