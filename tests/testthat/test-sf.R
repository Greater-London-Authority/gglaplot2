test_that("layers of boundaries stack without a message about the coordinate system", {
  skip_if_not_installed("sf")
  # the tests run with ggplot2's messages quietened; this one listens for one
  withr::local_options(list(rlib_message_verbosity = "default"))
  expect_no_message(two <- ggplot(gla_boroughs) + geom_gla_sf() + geom_gla_sf(fill = NA))
  expect_s3_class(two$coordinates, "CoordSf")
  expect_length(two$layers, 2)
  # a coord of the caller's replaces the house's without one either
  expect_no_message(own <- ggplot(gla_boroughs) + geom_gla_sf() + coord_sf(crs = 4326))
  expect_equal(own$coordinates$crs, 4326)
  # still no graticule
  expect_null(two$coordinates$datum)
  expect_no_error(draw(two + theme_gla_map()))
})
