testthat::test_that("vegnett_to_R converts road network with keep_all_attributes and ferry options", {
  vegnett_list <- vegnett_to_R(
    vegnett = vegnett_sampledata,
    year = 2021,
    fromnodeID = "FROMNODEID",
    tonodeID = "TONODEID",
    FT_minutes = "FT_MINUTES",
    TF_minutes = "TF_MINUTES",
    meters = "SHAPE_LENGTH",
    ferry = TRUE,
    turn_restrictions = FALSE,
    keep_all_attributes = TRUE
  )

  testthat::expect_s3_class(vegnett_list[[1]], "tbl_graph")
  testthat::expect_s3_class(vegnett_list[[2]], "sf")
  testthat::expect_s3_class(vegnett_list[[3]], "data.frame")
  testthat::expect_type(vegnett_list[[4]], "list")
  testthat::expect_type(vegnett_list[[5]], "list")

  vegnett_slank <- vegnett_to_R(
    vegnett = vegnett_sampledata,
    year = 2021,
    fromnodeID = "FROMNODEID",
    tonodeID = "TONODEID",
    FT_minutes = "FT_MINUTES",
    TF_minutes = "TF_MINUTES",
    meters = "SHAPE_LENGTH",
    ferry = 15,
    turn_restrictions = FALSE,
    keep_all_attributes = FALSE
  )

  testthat::expect_true(all(c("from", "to", "minutes", "meters", "geometry") %in% names(vegnett_slank[[3]])))
  testthat::expect_lt(ncol(vegnett_slank[[3]]), ncol(vegnett_list[[3]]))
})
