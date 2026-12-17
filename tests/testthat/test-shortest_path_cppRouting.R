testthat::test_that("shortest_path_cppRouting works for all, min, and max in minutes and meters", {
  from_ids <- c(1, 5, 10, 25, 30)
  to_ids <- c(15, 20, 32, 33)

  res_all <- shortest_path_cppRouting(
    from_node_ID = from_ids,
    to_node_ID = to_ids,
    unit = "minutes",
    dist = "all",
    graph_cppRouting_object = graph_cppRouting_minutes_sampledata
  )
  testthat::expect_s3_class(res_all, "data.frame")
  testthat::expect_equal(nrow(res_all), length(from_ids) * length(to_ids))
  testthat::expect_true(all(c("from_nodeID", "to_nodeID", "minutes") %in% names(res_all)))

  res_min <- shortest_path_cppRouting(
    from_node_ID = from_ids,
    to_node_ID = to_ids,
    unit = "minutes",
    dist = "min",
    graph_cppRouting_object = graph_cppRouting_minutes_sampledata
  )
  testthat::expect_equal(nrow(res_min), 2L)
  testthat::expect_true(all(!is.na(res_min$minutes)))

  res_max <- shortest_path_cppRouting(
    from_node_ID = from_ids,
    to_node_ID = to_ids,
    unit = "meters",
    dist = "max",
    graph_cppRouting_object = graph_cppRouting_meters_sampledata
  )
  testthat::expect_equal(nrow(res_max), 2L)
  testthat::expect_true(all(res_max$meters >= 0))
})
