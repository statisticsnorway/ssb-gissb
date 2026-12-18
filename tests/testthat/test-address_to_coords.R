testthat::test_that("address_to_coords validates input without contacting the API", {
  res_invalid <- address_to_coords(
    zip_code = "abc",
    address = "Schweigaards gate 10",
    format = "data.frame"
  )
  testthat::expect_s3_class(res_invalid, "data.frame")
  testthat::expect_equal(res_invalid$trefftype, "ugyldig_inndata")

  testthat::expect_error(
    address_to_coords(zip_code = character(0), address = "Schweigaards gate 10"),
    "cannot be empty"
  )

  testthat::expect_error(
    address_to_coords(zip_code = c("0177", "0185"), address = c("A 1", "B 2", "C 3")),
    "same length"
  )
})

testthat::test_that("address_to_coords fails gracefully when API is unavailable or returns coordinates when available", {
  coords <- suppressMessages(
    address_to_coords(zip_code = "0177", address = "Akersveien 26", timeout = 5)
  )
  testthat::expect_true(is.null(coords) || inherits(coords, "sf"))
})
